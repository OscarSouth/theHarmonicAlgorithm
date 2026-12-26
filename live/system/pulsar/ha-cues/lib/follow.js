// follow: which of the lines in play a pane should show. The newest to light
// wins, and of several that light together the topmost.
//
//   pick(before, targets, clock) -> { newest, record }
//
//   targets  [{row, text}]: the followed lines in play in one editor
//   before   the record the last call for that editor returned, or null
//   clock    a number that grows from call to call
//   newest   {row, key} of the line to show, or null when none is in play
//
// A line is known by its text, so an edit that moves it to another row does
// not make it new. A line that goes dark and lights again is new.

function pick(before, targets, clock) {
  const record = new Map();   // key -> {since, row}
  for (const { row, text } of targets) {
    const key = text.trim();
    if (record.has(key)) continue;   // the topmost of two lines that read alike
    const was = before && before.get(key);
    record.set(key, { since: was ? was.since : clock, row });
  }
  let newest = null;
  for (const [key, { since, row }] of record) {
    if (!newest || since > newest.since || (since === newest.since && row < newest.row)) {
      newest = { key, since, row };
    }
  }
  return { newest: newest && { row: newest.row, key: newest.key }, record };
}

module.exports = { pick };
