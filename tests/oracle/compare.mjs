import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { join } from 'node:path';
import { isDeepStrictEqual, parseArgs } from 'node:util';
import { fixtures, official } from './official.mjs';
import { boundaries, randomPairs, regressions, requests, timeLimitSample } from './cases.mjs';

const { values } = parseArgs({
  options: {
    mode: { type: 'string' },
    module: { type: 'boolean' },
    editor: { type: 'boolean' },
    regressions: { type: 'boolean' },
    seed: { type: 'string', default: '20261212' },
    count: { type: 'string', default: '64' },
    'timeout-sample': { type: 'boolean' },
    case: { type: 'string' },
  },
});
const allModes = ['advanced'];
if (values.mode) assert(allModes.includes(values.mode));
const seed = Number(values.seed);
const count = Number(values.count);
for (const n of [count, seed]) assert(Number.isSafeInteger(n) && n >= 0 && n < 2 ** 32);

const probe = process.env.PROBE || join(import.meta.dirname, '../../native/target/release/probe');
function run(batch) {
  const executable = values.module ? process.env.EMACS || 'emacs' : probe;
  const args = values.module ? ['-Q', '--batch', '-l', join(import.meta.dirname, 'module.el')] : [];
  const result = spawnSync(executable, args, {
    timeout: 120000,
    encoding: 'utf8',
    input: batch.map(r => JSON.stringify(r)).join('\n') + '\n',
    maxBuffer: 64 * 1024 * 1024,
  });
  if (result.error) throw result.error;
  if (result.stderr) console.error(result.stderr);
  assert.equal(result.status, 0, 'probe exit status ' + result.status + ' signal ' + result.signal);
  const results = result.stdout.trimEnd().split('\n').map(s => JSON.parse(s));
  assert.equal(results.length, batch.length, 'probe response count');
  return results;
}

function reconstruct({ a, b }, result) {
  const edits = result.changes.flatMap(c => c.inner);
  let s = a;
  for (const [start, end, otherStart, otherEnd] of edits.reverse()) {
    assert(0 <= start && start <= end && end <= a.length);
    assert(0 <= otherStart && otherStart <= otherEnd && otherEnd <= b.length);
    s = s.slice(0, start) + b.slice(otherStart, otherEnd) + s.slice(end);
  }
  assert.equal(s, b, 'edits must reproduce the new text');
}

// Rust reports Emacs character offsets per line and the positions of
// UTF-16 high surrogates separately from the VS Code diff result.
function expectedIndex(text) {
  const high = [], lines = [0];
  let scalar = 0;
  for (const c of text) {
    if (c.length === 2) high.push(scalar + high.length);
    scalar++;
    if (c === '\n') lines.push(scalar);
  }
  lines.push(scalar);
  return { lines, high };
}

function compare(mode) {
  const pairs = (values.regressions ? regressions : [...fixtures, ...boundaries, ...randomPairs(count, seed)])
    .filter(([name]) => !values.case || name === values.case);
  assert(pairs.length > 0, 'unknown case');
  let failed = 0, total = 0, moves = 0, editedMoves = 0;
  const tests = [...requests(mode, pairs)];
  if (values.editor) for (const { request } of tests) request.ui = true;
  for (let base = 0; base < tests.length; base += 256) {
    const batch = tests.slice(base, base + 256);
    const actual = run(batch.map(t => t.request));
    batch.forEach(({ name, request }, i) => {
      const expected = official(request);
      if (values.editor && actual[i].index) {
        assert.deepEqual(actual[i].index, [expectedIndex(request.a), expectedIndex(request.b)]);
        delete actual[i].index;
      } else if (values.editor && !actual[i].error) {
        assert.fail('missing point index');
      }
      assert.equal(expected.hit_timeout, false);
      total++;
      moves += expected.moves.length;
      editedMoves += expected.moves.filter(m => m.changes.length).length;
      if (!isDeepStrictEqual(actual[i], expected)) {
        // A failing case can be replayed alone. Never sort, combine, or deduplicate edits.
        if (failed < 5 || values.case) {
          console.error(JSON.stringify({ name, request, expected, actual: actual[i] }));
        }
        failed++;
      }
    });
  }
  if (!values.case && !values.regressions) assert(editedMoves > 0, 'coverage must include non-empty move changes');
  console.log(JSON.stringify({ mode, editor: !!values.editor, module: !!values.module,
    pairs: pairs.length, total, failed, moves, editedMoves }));
  if (failed) process.exitCode = 1;
}

for (const mode of values.mode ? [values.mode] : allModes) {
  if (values['timeout-sample']) {
    const request = timeLimitSample(mode);
    if (values.editor) request.ui = true;
    const expected = official(request);
    const [actual] = run([request]);
    if (values.editor) delete actual.index;
    for (const result of [expected, actual]) {
      assert.equal(typeof result.hit_timeout, 'boolean');
      reconstruct(request, result);
    }
    console.log(JSON.stringify({ mode, timeout: 1, officialHit: expected.hit_timeout,
      rustHit: actual.hit_timeout, equal: isDeepStrictEqual(actual, expected) }));
  } else {
    compare(mode);
  }
}
