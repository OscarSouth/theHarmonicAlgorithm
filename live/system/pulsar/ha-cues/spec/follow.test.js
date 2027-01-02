// node --test spec/
const test = require('node:test');
const assert = require('node:assert');
const fs = require('node:fs');
const path = require('node:path');
const { pick, mapped } = require('../lib/follow');

const bar = (row, a, b) => ({ row, text: `      ,bars ${a} ${b} $ stack [silence` });

test('a row of the tempo map is told from a row of the score', () => {
  assert.ok(mapped('  ,bars 80 109  $ bpm (114 * 4 / 3)'));
  assert.ok(mapped('  [bars 0 0     $ bpm (tempo / 4)'));
  assert.ok(!mapped('      ,bars 80 81 $ stack [silence'));
  assert.ok(!mapped('      ,bars 1 4 $ dk "bd" "[1 0 0 1]/4"'));
  assert.ok(!mapped('tempo = 105 * 4 / 3'));
});

// The editor scrolls from a `mousewheel` listener, and Chromium calls those
// only on an element with no `wheel` listener: one added here stops the wheel.
test('no wheel listener is put on an editor', () => {
  const main = fs.readFileSync(path.join(__dirname, '../lib/main.js'), 'utf8');
  assert.ok(!/addEventListener\(\s*['"]wheel['"]/.test(main));
});

test('nothing in play shows nothing', () => {
  assert.strictEqual(pick(null, [], 1).newest, null);
});

test('of lines that light together, the topmost', () => {
  const { newest } = pick(null, [bar(40, 1, 9), bar(12, 1, 4)], 1);
  assert.strictEqual(newest.row, 12);
});

test('the newest to light wins over one still in play', () => {
  const first = pick(null, [bar(12, 1, 9)], 1);
  const { newest } = pick(first.record, [bar(12, 1, 9), bar(40, 3, 9)], 2);
  assert.strictEqual(newest.row, 40);
});

test('a line an edit moves is not new', () => {
  const first = pick(null, [bar(12, 1, 9)], 1);
  const second = pick(first.record, [bar(12, 1, 9), bar(40, 3, 9)], 2);
  const { newest } = pick(second.record, [bar(15, 1, 9), bar(43, 3, 9)], 3);
  assert.deepStrictEqual(newest, { row: 43, key: second.newest.key });
});

test('a line that goes dark and lights again is new', () => {
  const a = pick(null, [bar(12, 1, 4), bar(40, 1, 9)], 1);
  const b = pick(a.record, [bar(40, 1, 9)], 2);
  assert.strictEqual(b.newest.row, 40);
  const c = pick(b.record, [bar(12, 1, 4), bar(40, 1, 9)], 3);
  assert.strictEqual(c.newest.row, 12);
});
