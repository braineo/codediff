// Adapted from heuristicSequenceOptimizations in VS Code.
// Copyright Microsoft Corporation. MIT, see LICENSE.txt.
use super::Span;
use super::sequence::{Chars, Lines, Sequence, trim, whitespace};

fn join(x: Span, y: Span) -> Span {
    [x[0].min(y[0]), x[1].max(y[1]), x[2].min(y[2]), x[3].max(y[3])]
}

fn size(s: Span) -> usize {
    (s[1] - s[0]) + (s[3] - s[2])
}

// The left pass compares trimmed hashes, the right pass compares exact lines.
// This asymmetry matters for adjacent edits separated only by indentation.
fn join_by_shifting<S: Sequence>(a: &S, b: &S, diffs: Vec<Span>) -> Vec<Span> {
    let mut left: Vec<Span> = Vec::with_capacity(diffs.len());
    for mut cur in diffs {
        let [x, xe, y, ye] = cur;
        if (x == xe || y == ye) && let Some(prev) = left.last_mut() {
            let gap = x - prev[1];
            let d = (1..=gap).take_while(|&i| {
                a.elements()[x - i] == a.elements()[xe - i] &&
                b.elements()[y - i] == b.elements()[ye - i]
            }).count();
            if d == gap {
                prev[1] = xe - d;
                prev[3] = ye - d;
                continue;
            }
            cur = cur.map(|i| i - d);
        }
        left.push(cur);
    }

    let mut result = Vec::with_capacity(left.len());
    for i in 0..left.len() {
        let mut cur = left[i];
        let [x, xe, y, ye] = cur;
        if (x == xe || y == ye) && let Some(next) = left.get_mut(i + 1) {
            let gap = next[0] - xe;
            let d = (0..gap).take_while(|&j| {
                a.strong(x + j, xe + j) && b.strong(y + j, ye + j)
            }).count();
            if d == gap {
                next[0] = x + d;
                next[2] = y + d;
                continue;
            }
            cur = cur.map(|j| j + d);
        }
        result.push(cur);
    }
    result
}

pub(super) fn optimize<S: Sequence>(a: &S, b: &S, diffs: Vec<Span>) -> Vec<Span> {
    let mut diffs = join_by_shifting(a, b, join_by_shifting(a, b, diffs));
    for i in 0..diffs.len() {
        let cur = diffs[i];
        let [x, xe, y, ye] = cur;
        if x != xe && y != ye {
            continue;
        }
        let before = if i == 0 { x } else { x - diffs[i - 1][1] - 1 };
        let after = if i + 1 == diffs.len() {
            a.elements().len() - xe
        } else {
            diffs[i + 1][0] - xe - 1
        };
        let (empty, changed, pivot, start, end) = if x == xe {
            (a, b, x, y, ye)
        } else {
            (b, a, y, x, xe)
        };
        let back = (1..=before.min(99)).take_while(|&d| changed.strong(start - d, end - d)).count();
        let forward = (0..after.min(100)).take_while(|&d| changed.strong(start + d, end + d)).count();
        if back + forward == 0 {
            continue;
        }
        let mut best = -1;
        for d in 0..=back + forward {
            let score = empty.boundary(pivot - back + d) +
                changed.boundary(start - back + d) + changed.boundary(end - back + d);
            if score > best {
                best = score;
                diffs[i] = cur.map(|v| v - back + d);
            }
        }
    }
    diffs
}

fn coalesce(mut diffs: Vec<Span>, repeat: usize, should_join: impl Fn(Span, Span) -> bool) -> Vec<Span> {
    if diffs.is_empty() {
        return diffs;
    }
    for _ in 0..repeat {
        let mut write = 0;
        for read in 1..diffs.len() {
            if should_join(diffs[write], diffs[read]) {
                diffs[write] = join(diffs[write], diffs[read]);
            } else {
                write += 1;
                diffs[write] = diffs[read];
            }
        }
        if write + 1 == diffs.len() {
            break;
        }
        diffs.truncate(write + 1);
    }
    diffs
}

pub(super) fn short_lines(a: &Lines<'_>, diffs: Vec<Span>) -> Vec<Span> {
    coalesce(diffs, 11, |prev, next| {
        (size(prev) > 5 || size(next) > 5) && a.text[prev[1]..next[0]].iter()
            .flat_map(|s| s.iter()).filter(|&&c| !whitespace(c)).take(5).count() <= 4
    })
}

fn overlap(x: Span, y: Span) -> usize {
    x[1].min(y[1]).saturating_sub(x[0].max(y[0])) +
    x[3].min(y[3]).saturating_sub(x[2].max(y[2]))
}

pub(super) fn words(a: &Chars, b: &Chars, mut diffs: Vec<Span>, force: bool) -> Vec<Span> {
    let word = |x, y| {
        let (sx, ex) = a.word(x, force)?;
        let (sy, ey) = b.word(y, force)?;
        Some([sx, ex, sy, ey])
    };
    // Invert into unchanged gaps. A word may straddle multiple gaps.
    let mut gaps = Vec::with_capacity(diffs.len() + 1);
    let (mut x, mut y) = (0, 0);
    for &[sx, ex, sy, ey] in &diffs {
        gaps.push([x, sx, y, sy]);
        (x, y) = (ex, ey);
    }
    gaps.push([x, a.text.len(), y, b.text.len()]);
    let (mut last_x, mut last_y) = (0, 0);
    let mut equal = gaps.into_iter().peekable();
    let original_count = diffs.len();
    while let Some(gap) = equal.next() {
        let [sx, ex, sy, ey] = gap;
        if sx == ex || sy == ey {
            continue;
        }
        for (x, y) in [(sx, sy), (ex - 1, ey - 1)] {
            if x < last_x || y < last_y {
                continue;
            }
            let Some(mut w) = word(x, y) else { continue };
            let mut matched = overlap(w, gap);
            while let Some(&next) = equal.peek() {
                if overlap(next, w) == 0 {
                    break;
                }
                let Some(v) = word(next[0], next[2]) else { break };
                matched += overlap(v, next);
                w = join(w, v);
                if w[1] < next[1] {
                    break;
                }
                equal.next();
            }
            if (force && matched < size(w)) || 3 * matched < 2 * size(w) {
                diffs.push(w);
            }
            (last_x, last_y) = (w[1], w[3]);
        }
    }
    if diffs.len() != original_count {
        diffs.sort_unstable_by_key(|s| s[0]);
    }
    coalesce(diffs, 1, |x, y| x[1] >= y[0])
}

pub(super) fn short_text(a: &Chars, b: &Chars, diffs: Vec<Span>) -> Vec<Span> {
    let diffs = coalesce(diffs, 1, |x, y| y[0] <= x[1] + 2 || y[2] <= x[3] + 2);
    let weight = |[x, xe, y, ye]: Span| {
        let left = (a.line_count(x, xe) * 40 + xe - x).min(130) as f64;
        let right = (b.line_count(y, ye) * 40 + ye - y).min(130) as f64;
        (left.powf(1.5) + right.powf(1.5)).powf(1.5)
    };
    let mut diffs = coalesce(diffs, 11, |prev, next| {
        let (lo, hi) = (prev[1], next[0]);
        if hi - lo > 500 || a.line_count(lo, hi) > 5 {
            return false;
        }
        let gap = trim(&a.text[lo..hi]);
        gap.len() <= 20 && !gap.iter().any(|&c| c == 10 || c == 13) &&
            weight(prev) + weight(next) > 130f64.powf(1.5).powf(1.5) * 1.3
    });

    // Grow long changes over small line suffixes/prefixes. Always clip to
    // *original* neighbor boundaries, then join if the results touch.
    let mut prev = [0; 4];
    for i in 0..diffs.len() {
        let cur = diffs[i];
        if size(cur) > 100 {
            let [x, xe, y, ye] = cur;
            let (lo, hi) = a.full_lines(x, xe);
            if lo < x && trim(&a.text[lo..x]).len() <= 3 {
                let d = (x - lo).min(x - prev[1]);
                diffs[i][0] -= d;
                diffs[i][2] = y.saturating_sub(d).max(prev[3]);
            }
            if xe < hi && trim(&a.text[xe..hi]).len() <= 3 {
                let next = diffs.get(i + 1).copied().unwrap_or([usize::MAX; 4]);
                diffs[i][1] = hi.min(next[0]);
                diffs[i][3] = (ye + hi - xe).min(next[2]);
            }
        }
        prev = cur;
    }
    coalesce(diffs, 1, |x, y| x[1] == y[0] && x[3] == y[2])
}
