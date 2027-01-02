// node --test spec/
const test = require('node:test');
const assert = require('node:assert');
const { CUES, read, cuesOf } = require('../lib/osc');

// An OSC message as the boot file's sender writes one.
function osc(address, args) {
  const str = (s) => {
    const b = Buffer.from(s, 'utf8');
    return Buffer.concat([b, Buffer.alloc(4 - (b.length % 4))]);
  };
  const tags = ',' + args.map((a) => (typeof a === 'number' ? 'i' : 's')).join('');
  const body = args.map((a) => {
    if (typeof a !== 'number') return str(a);
    const b = Buffer.alloc(4);
    b.writeInt32BE(a);
    return b;
  });
  return Buffer.concat([str(address), str(tags), ...body]);
}

const cues = ['/ha/cues', [12, 1, 'B · kin 0.50', 2, '3 5', '0:3 8:2', 'strg bass']];

test('a cue message reads as the bar, row, state and the words in play', () => {
  const msg = read(osc(...cues));
  assert.strictEqual(msg.address, '/ha/cues');
  assert.strictEqual(msg.tags, CUES);
  assert.deepStrictEqual(cuesOf(msg.args), {
    bar: 12, row: 1, label: 'B · kin 0.50', state: 2,
    warp: [3, 5], order: [[0, 3], [8, 2]], sections: ['strg', 'bass'],
  });
});

test('clear and follow read with their own tags', () => {
  assert.deepStrictEqual(read(osc('/ha/clear', [])), { address: '/ha/clear', tags: '', args: [] });
  assert.deepStrictEqual(read(osc('/ha/follow', [1])), { address: '/ha/follow', tags: 'i', args: [1] });
});

test('a packet cut short reads as nothing, at every length', () => {
  const whole = osc(...cues);
  for (let n = 0; n < whole.length; n++) {
    const msg = read(whole.subarray(0, n));
    assert.ok(msg === null || msg.tags !== CUES, `cut at ${n}`);
  }
});

test('a cue message with an argument of the wrong type is not taken for cues', () => {
  const [address, args] = cues;
  const msg = read(osc(address, [...args.slice(0, 4), 35, ...args.slice(5)]));
  assert.notStrictEqual(msg.tags, CUES);
});

test('what is not an OSC message reads as nothing', () => {
  assert.strictEqual(read(Buffer.from('hello')), null);
  assert.strictEqual(read(Buffer.alloc(0)), null);
  assert.strictEqual(read(Buffer.concat([osc('/ha/cues', []).subarray(0, 12), Buffer.from('xyz\0')])), null);
});
