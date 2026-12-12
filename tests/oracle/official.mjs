// Exercise the exported DefaultLinesDiffComputer implementation.
// We convert the public ranges to coordinates, never re-diff them.
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { build } from 'esbuild';
import { commit, root } from './pin.mjs';

const source = process.env.VSCODE_SRC || root;
const read = path => readFileSync(join(source, path), 'utf8');
const pkg = JSON.parse(read('package.json'));

const directory = 'src/vs/editor/test/node/diffing/fixtures';
const inputFiles = [];
export const fixtures = readdirSync(join(source, directory), { withFileTypes: true })
  .filter(d => d.isDirectory()).map(d => d.name).sort().map(name => {
    const dir = directory + '/' + name;
    const files = readdirSync(join(source, dir));
    const input = side => {
      const path = dir + '/' + files.find(f => f.startsWith(side + '.'));
      inputFiles.push(path);
      return read(path).replace(/\r\n?/g, '\n');
    };
    return ['vscode/' + name, input(1), input(2)];
  });
assert.equal(fixtures.length, 58);

// These methods are private to browser classes. Compile only their unmodified
// static-input branches, with a minimal ITextModel. They are covered by the pin.
const widget = 'src/vs/editor/browser/widget/diffEditor/';
function extract(file, begin, end) {
  const path = widget + file;
  inputFiles.push(path);
  const text = read(path);
  const start = text.indexOf(begin);
  const finish = text.indexOf(end, start);
  assert(start >= 0 && finish > start, 'could not locate ' + begin);
  return text.slice(start, finish);
}
const normalization = extract('diffEditorViewModel.ts', 'function normalizeDocumentDiff(', 'interface SerializedState');
const shortcut = extract('diffProviderFactoryService.ts', '// This significantly speeds up', 'const uriKey =');

const bundle = await build({
  absWorkingDir: source,
  stdin: {
    contents: `
      import { DetailedLineRangeMapping, RangeMapping } from './src/vs/editor/common/diff/rangeMapping.ts';
      import { LineRange } from './src/vs/editor/common/core/ranges/lineRange.ts';
      export { Range } from './src/vs/editor/common/core/range.ts';
      export function fastPath(original, modified) { ${shortcut} }
      ${normalization}
      export { normalizeDocumentDiff };
      export { createExternalLinesDiffComputer } from './src/vs/editor/common/diff/externalLinesDiffComputer.ts';
      export { DefaultLinesDiffComputer } from './src/vs/editor/common/diff/defaultLinesDiffComputer/defaultLinesDiffComputer.ts';
      export { PositionOffsetTransformer } from './src/vs/editor/common/core/text/positionToOffset.ts';
    `,
    resolveDir: source,
    loader: 'ts',
  },
  write: false,
  bundle: true,
  platform: 'node',
  format: 'esm',
  metafile: true,
  target: 'node22',
});

// Hash actual transitive inputs, independent of archive compression and checkout path.
const hash = createHash('sha256');
for (const path of [...Object.keys(bundle.metafile.inputs), ...inputFiles, 'package.json'].sort()) {
  if (path !== '<stdin>') hash.update(path).update('\0').update(read(path)).update('\0');
}
const sha = hash.digest('hex');
assert.equal(sha, '59bd87594019388f722302c8fcb9b7360232876bcae9ac81de998daec7456343', 'reference sources changed: ' + sha);
console.error(`VS Code ${pkg.version} @ ${commit}`);

const upstream = await import('data:text/javascript;base64,' +
  Buffer.from(bundle.outputFiles[0].contents).toString('base64'));
const computers = {
  'advanced': new upstream.DefaultLinesDiffComputer(),
};

function lines({ original: x, modified: y }) {
  return [x.startLineNumber - 1, x.endLineNumberExclusive - 1,
          y.startLineNumber - 1, y.endLineNumberExclusive - 1];
}

function model(lines) {
  return {
    getLineCount: () => lines.length,
    getLineMaxColumn: n => lines[n - 1].length + 1,
    getFullModelRange: () => new upstream.Range(1, 1, lines.length, lines.at(-1).length + 1),
  };
}

export function official({ a, b, mode, ignore_trim, moves, subwords, timeout, ui }) {
  const first = a.split('\n'), second = b.split('\n');
  const x = model(first), y = model(second);
  const early = ui ? upstream.fastPath(x, y) : undefined;
  const raw = early ?? computers[mode].computeDiff(first, second, {
    ignoreTrimWhitespace: ignore_trim,
    computeMoves: moves,
    extendToSubwords: subwords,
    maxComputationTimeMs: timeout,
  });
  const result = ui ? upstream.normalizeDocumentDiff(raw, x, y) : raw;
  const left = new upstream.PositionOffsetTransformer(a);
  const right = new upstream.PositionOffsetTransformer(b);
  function change(c) {
    return {
      lines: lines(c),
      inner: c.innerChanges.map(r => {
        const x = left.getOffsetRange(r.originalRange);
        const y = right.getOffsetRange(r.modifiedRange);
        return [x.start, x.endExclusive, y.start, y.endExclusive];
      }),
    };
  }
  return {
    changes: result.changes.map(change),
    moves: result.moves.map(m => ({
      lines: lines(m.lineRangeMapping),
      changes: m.changes.map(change),
    })),
    hit_timeout: early ? early.quitEarly : raw.hitTimeout,
  };
}
