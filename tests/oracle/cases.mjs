const block = [
  'function renderTitle(title) {',
  '  const clean = title.trim()',
  '  return clean.toUpperCase()',
  '}',
].join('\n');
const stable = Array.from({ length: 12 }, (_, i) => 'stable unchanged body ' + i).join('\n');

export const boundaries = [
  ['empty', '', ''],
  ['package-divergence', '\n\na\n', '\n\n \n'],
  ['empty-left', '', 'one\ntwo\n'],
  ['empty-right', 'one\ntwo\n', ''],
  ['newline-only', '', '\n'],
  ['add-final-lf', 'x', 'x\n'],
  ['delete-final-lf', 'x\n\n', 'x\n'],
  ['delete-first', 'x\ny', 'y'],
  ['insert-last', 'z', 'z\nlast'],
  ['whitespace', '\tfoo   \na b\n ', ' foo\na  b\n\t'],
  ['non-ascii-trim', '\ufeffa\n\u2028b\nc\u00a0', 'a\nb\nc'],
  ['graphemes', '汉字👩‍💻e\u0301 abc', '汉语👩‍🚀é abc'],
  ['surrogates', '😀a\n😀b', '😃a\n😃b'],
  ['null', 'a\0b\n', 'ab\n\0'],
  ['weighted-unicode', '中文中文中文中文\nabcdefghijklm', 'abcdefghijklm\n中文中文中文中文'],
  ['camelCase', 'let x = HTTPResponseBody + getLeftIndex', 'let x = HttpResponseText + getRightIndex'],
  ['repeat', 'a\nb\na\nb\n\na\nb', 'b\na\nb\n\na\nb\na'],
  ['move-in-insertion', 'moving1\nmoving2\nmoving3\nstatic1\nstatic2\nstatic3\nstatic4',
    'static1\nstatic2\nstatic3\nstatic4\nextra long added line\nmoving1\nmoving2\nmoving3'],
  ['move-edit', block + '\n' + stable, stable + '\n' + block.replace('trim()', 'trimStart()')],
  ...[499, 500, 501].map(n => ['char-threshold-' + n, 'x' + 'a'.repeat(248), 'y' + 'a'.repeat(n - 250)]),
  ...[1699, 1700, 1701].map(n => [
    'line-threshold-' + n,
    Array.from({length: 850}, (_, i) => 'row ' + i).join('\n'),
    Array.from({length: n - 850}, (_, i) => i === 200 ? 'changed' : 'row ' + i).join('\n'),
  ]),
];

export function* randomPairs(count, seed) {
  let state = seed;
  const next = n => {
    state = (Math.imul(1664525, state) + 1013904223) >>> 0;
    return Math.floor(state / (2 ** 32) * n);
  };
  const pick = xs => xs[next(xs.length)];
  const tokens = ['', ' ', '  ', '\t', '中文', '😅', 'id', 'Id', 'ID', '.', '_', '{', ';', '0', 'á', 'foo', '}', '(', ')', '\u00a0'];
  const line = () => Array.from({ length: next(12) }, () => pick(tokens)).join('');
  for (let i = 0; i < count; i++) {
    const left = Array.from({ length: 1 + next(35) }, line);
    const right = left.slice();
    const changes = next(12) + 1;
    for (let j = 0; j < changes; j++) {
      const at = next(right.length + 1);
      switch (next(6)) {
        case 0: right.splice(at, next(5) + 1); break;
        case 1: right.splice(at, 0, line()); break;
        case 2: right.splice(at, 1, line()); break;
        case 3: right.splice(at, 1, '\t' + (right[at] || '') + ' '); break;
        case 4: right.splice(at, 0, pick(left)); break;
        case 5: {
          const moved = right.splice(at, next(6) + 1);
          right.splice(next(right.length + 1), 0, ...moved);
          break;
        }
      }
    }
    yield ['random/' + seed + '/' + i, left.join('\n'), right.join('\n')];
  }
}

export function* requests(mode, pairs) {
  for (const [name, a, b] of pairs) {
    for (const ignore_trim of [false, true]) {
      for (const moves of [false, true]) {
        for (const subwords of [false, true]) {
          yield { name, request: { a, b, mode, ignore_trim, moves, subwords, timeout: 0 } };
        }
      }
    }
  }
}

export function timeLimitSample(mode) {
  // Force expensive work even on a fast machine. The two clocks need not agree.
  const a = Array.from({ length: 1800 }, (_, i) => 'alpha ' + i).join('\n');
  const b = Array.from({ length: 1800 }, (_, i) => 'beta ' + i).join('\n');
  return { a, b, mode, ignore_trim: false, moves: false, subwords: false, timeout: 1 };
}

// Minimized and preserved failures from differential testing of the Rust port.
export const regressions = [
  ['dp-ulp-gaps',
    "\n\n;,\n\nd😃aBAaDDcc\n\t\n\na\nbb😀😃3\n  \n,\n3\taDDcBAaDc\u00a0\nabcc;$$;😀\n\n😀,aDca\tabcc\n;aDc  aDDcaDc3\u00a0  \ufeff\nb😀⌛\na\ta😀\ufeffb\ufeff\n\t3$",
    "\n;,\nB;abc\u00a0\u00a0b\ufeff\n\n    cb\u00a0😀;\u00a0\n3BAa\n\na\nbb😀😃3\n  \n,\n3\taDDcBAaDc\u00a0\nabcc;$$;😀\n\n😀,aDca\tabcc\n;aDc  aDDcaDc3\u00a0  \ufeff\nb😀⌛\na\ta😀\ufeffb\ufeff\n😀\na  abcB\ufeff,"],
  ['dp-ulp',
    "\t⌛\n\n  \n\n\u00a0\n\tBA😀\nBA\ufeff\naabc\n\n",
    "\t⌛\nca$\u00a0😃c\ufeffaDca;BA  \nbda\n\n\td\t\ufeffb⌛⌛\nBAb  aDc;\n\n\u00a0\n\tBA😀\nBA\ufeff\naabc\n\n\n\u00a0aB\n3\ufeff  \t$d\naDc\n\n😃dba\t  \n\nB\n😃"],
  ['myers-clipped-line',
    "\n".repeat(524) + "aDDc\t\ndaDDc\n😃d\naDDc😃\t😃  ",
    "\n".repeat(143) + "aDDc\n3;\ufeffb  ,cb"],
  ['myers-parity',
    "\na\n".repeat(361) + "BA😀a",
    "\na\n".repeat(194) + "BA😃\taDc;\t$"],
];
