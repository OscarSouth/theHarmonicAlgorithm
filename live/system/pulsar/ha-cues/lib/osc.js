// osc: the messages ha-cues hears on its port, read from a UDP packet.
//
//   read(buf)    -> {address, tags, args}, or null
//   cuesOf(args) -> the cues of an `/ha/cues` message whose tags are CUES
//
//   tags   the type tags after the comma: CUES for /ha/cues, 'i' for
//          /ha/follow, '' for /ha/clear
//
// A packet that is not one whole OSC message of i, f and s arguments (cut
// short, a bundle, another type) reads as null, so nothing another process
// sends to the port can throw inside the socket's handler.

const CUES = 'iisisss';

function oscString(buf, i) {
  const end = buf.indexOf(0, i);
  if (end < 0) throw new RangeError('OSC string without its terminator');
  return [buf.toString('utf8', i, end), (Math.floor(end / 4) + 1) * 4];
}

function parse(buf) {
  let [address, i] = oscString(buf, 0);
  let tags;
  [tags, i] = oscString(buf, i);
  if (!tags.startsWith(',')) return null;
  tags = tags.slice(1);
  const args = [];
  for (const t of tags) {
    if (t === 'i') { args.push(buf.readInt32BE(i)); i += 4; }
    else if (t === 'f') { args.push(buf.readFloatBE(i)); i += 4; }
    else if (t === 's') { let v; [v, i] = oscString(buf, i); args.push(v); }
    else return null;
  }
  return i <= buf.length ? { address, tags, args } : null;
}

function read(buf) {
  try { return parse(buf); } catch (err) { return null; }
}

function cuesOf(args) {
  const [bar, row, label, state, warp, order, sections] = args;
  const words = (s) => s.split(' ').filter(Boolean);
  return {
    bar, row, label, state,
    warp: words(warp).map(Number),
    order: words(order).map((w) => w.split(':').map(Number)),
    sections: words(sections),
  };
}

module.exports = { CUES, read, cuesOf };
