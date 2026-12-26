// node --test spec/
const test = require('node:test');
const assert = require('node:assert');
const { pick } = require('../lib/follow');

const bar = (row, a, b) => ({ row, text: `      ,bars ${a} ${b} $ stack [silence` });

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
