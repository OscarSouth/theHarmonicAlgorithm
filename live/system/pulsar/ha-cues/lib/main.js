// ha-cues: lights where a Harmonic Algorithm piece is, in the .tidal files on
// screen. The info thread in live/BootTidal.hs (started by `display order k` in a
// launcher) sends one OSC message to UDP 6014 whenever a cue changes:
//
//   /ha/cues  i bar  i row  s label  i state  s warp  s order  s sections
//   /ha/clear
//   /ha/follow  i on
//
//   bar       the printed bar (-1: none)
//   row       the form row in play, counted from 0 as written (-1: none)
//   label     the row's progress and levels, shown after the row
//   state     the chord or key state selected, counted from 0 (-1: none)
//   warp      columns, counted from 1, of the selection literal's words in play
//   order     "offset:length …" of the assemble order's words in play
//   sections  the sounding streams, by name
//
// What lights is found by convention in the text of each visible editor.
// Commented lines (`--`) never light.
//   sections   the stream's head (`strg f k d = p "strg"`, `[a, b] = section
//              piece <$> ["a", "b"]`) and every line opening `[name` or
//              `,name` (the launcher entry); a stream with no head matches its
//              own name
//   form row   the row-th `rh`/`at` node in the file, with the label at the
//              end of its line; a one-node form does not light
//   state      the row-th line of the list under `name =`, where name is the
//              current node's progression (its last word)
//   bar        every `bars n m` with n <= bar <= m
//   warp       the words at those columns in each `warp "…"`
//   order      the words at those offsets in `order = "…"`
//
// Following (`,follow` in a launcher; `launch` ends it) keeps each visible file
// on the newest line to light: a score's `bars` block (the tempo map's rows
// light and are not followed), or in a file with none a section's head. The
// view moves and the cursor stays, so a key pressed in a file brings its view
// back to the cursor. Any touch leaves that file alone for a while, and then
// it is followed again: FOLLOW_AFTER for a key, a click or a move of the
// cursor, FOLLOW_AFTER_SCROLL for the wheel or the scrollbar, which is reading
// elsewhere. When the piece ends (`/ha/clear`) a file that following moved goes
// back to its cursor; one the reader has touched since stays where it was put.

const dgram = require('dgram');
const { CompositeDisposable, Disposable, Range } = require('atom');
const { pick, mapped } = require('./follow');
const { CUES, read, cuesOf } = require('./osc');

const PORT = 6014;
const FOLLOW_AFTER = 2000;          // ms
const FOLLOW_AFTER_SCROLL = 5000;   // ms
const BARS = /\bbars\s+(\d+)\s+(\d+)\b/g;

// ---- reading the code -----------------------------------------------------

// The code of a line: '' for a comment line, otherwise the text before a
// trailing `--` comment that sits outside quotes.
function codeOf(line) {
  if (/^\s*--/.test(line)) return '';
  let quoted = false;
  for (let i = 0; i < line.length - 1; i++) {
    if (line[i] === '"') quoted = !quoted;
    else if (!quoted && line[i] === '-' && line[i + 1] === '-') return line.slice(0, i);
  }
  return line;
}

// The extent of the word starting at column c.
function wordAt(text, c) {
  let e = c;
  while (e < text.length && /[0-9A-Za-z.\-:~%]/.test(text[e])) e++;
  return e > c ? [c, e] : null;
}

const FORM_NODE = /(^|[\s\[,(])(rh|at)'?\s+[-\d.]/g;
const STREAM_HEAD = /^\s*([a-z]\w*)(?![\w'])[^=]*=\s*p\s+"([^"]+)"/;
const SECTION_HEAD = /^\s*\[([\w\s,']+)\]\s*=\s*section\b.*<\$>\s*\[([^\]]*)\]/;

function scan(editor) {
  const lines = editor.getBuffer().getLines();
  const code = lines.map(codeOf);
  const nodes = [];        // [{row, col, name}]
  const heads = [];        // [{row, fns, streams}]
  code.forEach((c, r) => {
    for (const m of c.matchAll(FORM_NODE)) {
      const start = m.index + m[1].length;
      const item = c.slice(start).split(/[,\]]/)[0];
      const ids = item.match(/[A-Za-z_]\w*/g) || [];
      nodes.push({ row: r, name: ids[ids.length - 1] });
    }
    let m = c.match(STREAM_HEAD);
    if (m) heads.push({ row: r, fns: [m[1]], streams: [m[2]] });
    m = c.match(SECTION_HEAD);
    if (m) heads.push({
      row: r,
      fns: m[1].split(',').map((s) => s.trim()),
      streams: (m[2].match(/"([^"]+)"/g) || []).map((s) => s.slice(1, -1)),
    });
  });
  return { lines, code, nodes, heads };
}

// The rows of the list under the last `name =`: the definition's line when
// the list opens on it, then lines opening `[` or `,`, up to the closing `]`,
// a blank line or the next top-level line. Comment lines are passed over.
function listRows(lines, code, name) {
  const def = new RegExp(`^${name}\\s*=`);
  let at = -1;
  code.forEach((c, r) => { if (def.test(c)) at = r; });
  if (at < 0) return [];
  const rows = code[at].replace(def, '').includes('[') ? [at] : [];
  for (let r = at + 1; r < code.length; r++) {
    if (lines[r].trim() === '') { if (rows.length) break; else continue; }
    const t = code[r].trim();
    if (t === '') continue;
    if (/^\S/.test(code[r]) || t.startsWith(']')) break;
    if (t.startsWith('[') || t.startsWith(',')) rows.push(r);
  }
  return rows;
}

// ---- the package ----------------------------------------------------------

module.exports = {
  activate() {
    this.cues = null;
    this.markers = [];
    this.pending = false;
    this.following = false;
    this.views = new Map();   // editor -> what follow knows of it
    this.clock = 0;
    this.subs = new CompositeDisposable();
    this.subs.add(atom.workspace.observeTextEditors((ed) =>
      this.subs.add(ed.onDidStopChanging(() => this.schedule()))));
    this.subs.add(atom.workspace.onDidStopChangingActivePaneItem(() => this.schedule()));

    this.socket = dgram.createSocket('udp4');
    this.socket.on('message', (buf) => this.receive(buf));
    // A port already taken (a second window, or a stale process) leaves this
    // window's cues dark, so it is said where the reader sees it.
    this.socket.on('error', (err) => {
      console.error(`ha-cues: UDP ${PORT}: ${err.message}`);
      if (err.code === 'EADDRINUSE') {
        atom.notifications.addWarning(`ha-cues: UDP ${PORT} is taken, so this window shows no cues`);
      }
    });
    this.socket.bind(PORT, '127.0.0.1');
  },

  deactivate() {
    this.socket.close();
    this.subs.dispose();
    for (const v of this.views.values()) v.subs.dispose();
    this.views.clear();
    this.clear();
    this.setLabel('');
  },

  receive(buf) {
    const msg = read(buf);
    if (!msg) return;
    if (msg.address === '/ha/clear') this.cues = null;
    else if (msg.address === '/ha/cues' && msg.tags === CUES) this.cues = cuesOf(msg.args);
    else if (msg.address === '/ha/follow' && msg.tags === 'i') return this.follow(msg.args[0] === 1);
    else return;
    this.schedule();
  },

  // One repaint per animation frame, however many messages arrive.
  schedule() {
    if (this.pending) return;
    this.pending = true;
    window.requestAnimationFrame(() => { this.pending = false; this.paint(); });
  },

  clear() {
    for (const m of this.markers) m.destroy();
    this.markers = [];
  },

  visibleEditors() {
    return atom.workspace.getPanes()
      .map((p) => p.getActiveItem())
      .filter((it) => atom.workspace.isTextEditor(it) && (it.getPath() || '').endsWith('.tidal'));
  },

  // The form row's label, drawn after the row's text by a ::after rule on the
  // .ha-cues-form line: an overlay decoration sits below its line, not on it.
  setLabel(text) {
    if (text === this.labelText) return;
    if (this.labelSheet) this.labelSheet.dispose();
    this.labelSheet = null;
    this.labelText = text;
    if (!text) return;
    const css = `"${text.replace(/[\\"]/g, '\\$&').replace(/\n/g, ' ')}"`;
    this.labelSheet = atom.styles.addStyleSheet(
      `atom-text-editor .line.ha-cues-form::after { content: ${css}; }`,
      { sourcePath: 'ha-cues-label' });
  },

  paint() {
    this.clear();
    const cues = this.cues;
    this.setLabel(cues ? cues.label : '');
    if (!cues) { this.rest(); return; }
    const editors = this.visibleEditors().map((ed) => ({ ed, ...scan(ed) }));

    // the function names each sounding stream plays under, from every head on screen
    const fnsOf = (stream) => {
      const fns = new Set();
      for (const e of editors) for (const h of e.heads) {
        h.streams.forEach((s, i) => { if (s === stream && h.fns[i]) fns.add(h.fns[i]); });
      }
      return fns.size ? fns : new Set([stream]);
    };
    const live = new Set();
    for (const s of cues.sections) for (const f of fnsOf(s)) live.add(f);

    for (const e of editors) {
      const { ed, lines, code, nodes, heads } = e;
      const scored = code.some((c) => c.search(BARS) >= 0 && !mapped(c));   // a score is followed by its bars
      const targets = [];
      const line = (r, ...classes) => this.decorate(ed, new Range([r, 0], [r, 0]),
        ...classes.flatMap((cls) => [{ type: 'line', class: cls }, { type: 'line-number', class: cls }]));
      const word = (r, c) => {
        const w = wordAt(lines[r], c);
        if (w) this.decorate(ed, new Range([r, w[0]], [r, w[1]]), { type: 'text', class: 'ha-cues-word' });
      };

      // sections: heads and launcher entries
      for (const h of heads) {
        if (!h.streams.some((s) => cues.sections.includes(s))) continue;
        line(h.row, 'ha-cues-live');
        if (!scored) targets.push({ row: h.row, text: lines[h.row] });
      }
      code.forEach((c, r) => {
        const m = c.match(/^\s*[\[,]\s*([a-z]\w*)(?![\w'])/);
        if (m && live.has(m[1])) line(r, 'ha-cues-live');
      });

      // the form row, its progress, and the state row of its progression
      const node = nodes.length ? nodes[Math.min(Math.max(cues.row, 0), nodes.length - 1)] : null;
      if (node && nodes.length > 1 && cues.row >= 0 && cues.row < nodes.length) {
        line(node.row, 'ha-cues-here', 'ha-cues-form');
      }
      if (node && node.name && cues.state >= 0) {
        const rows = listRows(lines, code, node.name);
        if (rows.length) line(rows[cues.state % rows.length], 'ha-cues-here');
      }

      // the bar
      if (cues.bar >= 0) {
        code.forEach((c, r) => {
          for (const m of c.matchAll(BARS)) {
            if (+m[1] <= cues.bar && cues.bar <= +m[2]) {
              line(r, 'ha-cues-here');
              if (!mapped(c)) targets.push({ row: r, text: lines[r] });
              break;
            }
          }
        });
      }

      // the selection step and the order's words
      code.forEach((c, r) => {
        for (const m of c.matchAll(/\bwarp\s+"/g)) {
          const q = m.index + m[0].length - 1;
          for (const x of cues.warp) word(r, q + x);
        }
        const o = c.match(/^\s*order\s*=\s*"/);
        if (o) {
          const q = o[0].length - 1;
          for (const [off, len] of cues.order) {
            this.decorate(ed, new Range([r, q + 1 + off], [r, q + 1 + off + len]),
              { type: 'text', class: 'ha-cues-word' });
          }
        }
      });

      this.aim(ed, targets);
    }
  },

  // ---- following ------------------------------------------------------------

  follow(on) {
    this.following = on;
    for (const [ed, v] of this.views) {
      clearTimeout(v.timer);
      if (on) this.settle(ed);
    }
  },

  // Nothing is in play: the piece has ended or been stopped. A view that
  // following moved, and the reader has not touched since, returns to its cursor.
  rest() {
    for (const [ed, v] of this.views) {
      clearTimeout(v.timer);
      v.record = null; v.row = null; v.key = null;
      if (v.away) ed.scrollToCursorPosition({ center: true });
      v.away = false;
    }
  },

  // What follow knows of an editor: the lines in play there (record), the row
  // to show, until when the file is the reader's (free), and whether following
  // has moved its view off its cursor (away).
  view(editor) {
    let v = this.views.get(editor);
    if (v) return v;
    v = { record: null, key: null, row: null, free: 0, timer: null, away: false, subs: new CompositeDisposable() };
    this.views.set(editor, v);
    const el = editor.getElement();
    const touch = (e) => this.touch(editor, e.type === 'keydown', FOLLOW_AFTER);
    const key = (e) => { if (!['Meta', 'Control', 'Alt', 'Shift'].includes(e.key)) touch(e); };
    // The wheel is heard by the name the editor itself scrolls by. A `wheel`
    // listener here would silence the editor's: Chromium gives a `mousewheel`
    // listener its turn only on an element that has no `wheel` listener.
    const wheel = () => this.touch(editor, false, FOLLOW_AFTER_SCROLL);
    // a press on a scrollbar is a scroll, like the wheel
    const press = (e) => {
      if (e.target.closest && e.target.closest('.vertical-scrollbar, .horizontal-scrollbar')) wheel();
      else touch(e);
    };
    el.addEventListener('keydown', key, true);
    el.addEventListener('mousedown', press, true);
    el.addEventListener('mousewheel', wheel, { passive: true });
    v.subs.add(
      new Disposable(() => {
        el.removeEventListener('keydown', key, true);
        el.removeEventListener('mousedown', press, true);
        el.removeEventListener('mousewheel', wheel);
        clearTimeout(v.timer);
      }),
      editor.onDidChangeCursorPosition(() => this.touch(editor, false, FOLLOW_AFTER)),
      editor.onDidDestroy(() => { v.subs.dispose(); this.views.delete(editor); }));
    return v;
  },

  // The reader's hand is on the file: it is theirs for `pause` ms more.
  touch(editor, key, pause) {
    const v = this.views.get(editor);
    if (!v) return;
    v.free = Math.max(v.free, Date.now() + pause);
    if (key && v.away && !this.cursorShows(editor)) editor.scrollToCursorPosition({ center: true });
    v.away = false;
    if (this.following) this.settle(editor);
  },

  cursorShows(editor) {
    const row = editor.getCursorScreenPosition().row;
    return editor.getFirstVisibleScreenRow() <= row && row <= editor.getLastVisibleScreenRow();
  },

  // The newest line in play in this editor, and the view on it when it changes.
  aim(editor, targets) {
    const v = this.view(editor);
    const { newest, record } = pick(v.record, targets, ++this.clock);
    v.record = record;
    v.row = newest ? newest.row : null;
    const changed = newest && newest.key !== v.key;
    v.key = newest ? newest.key : null;
    if (changed && this.following) this.settle(editor);
  },

  // Show the row now, or once the editor has been left alone long enough.
  settle(editor) {
    const v = this.views.get(editor);
    if (!v) return;
    clearTimeout(v.timer);
    if (!this.following || v.row === null) return;
    const wait = v.free - Date.now();
    if (wait > 0) { v.timer = setTimeout(() => this.settle(editor), wait); return; }
    if (!this.visibleEditors().includes(editor)) return;
    const el = editor.getElement();
    const top = el.pixelPositionForBufferPosition([v.row, 0]).top;
    el.setScrollTop(Math.max(0, top - el.getHeight() / 4));
    v.away = true;
  },

  decorate(editor, range, ...decorations) {
    const marker = editor.markBufferRange(range, { invalidate: 'never' });
    for (const d of decorations) editor.decorateMarker(marker, d);
    this.markers.push(marker);
  },
};
