// Port of VS Code computeMovedLines.ts and the LineRangeFragment in utils.ts.
// Copyright (c) Microsoft Corporation. Licensed under the MIT License.
// All line ranges here are zero based and half open.
use super::{Budget, algorithms, trim};
use crate::Change;
use std::collections::HashMap;

type Mapping = [usize; 4];

struct Histogram {
    counts: HashMap<u16, usize>,
    total: usize,
}

impl Histogram {
    fn of(lines: &[&[u16]]) -> Self {
        let mut counts = HashMap::new();
        let mut total = lines.len();
        for line in lines {
            total += line.len();
            for &ch in *line {
                *counts.entry(ch).or_default() += 1;
            }
        }
        *counts.entry(10).or_default() += lines.len();
        Self { counts, total }
    }

    fn similarity(&self, other: &Self) -> f64 {
        // Sum of absolute differences equals total - twice the intersection.
        let (small, large) = if self.counts.len() <= other.counts.len() {
            (self, other)
        } else {
            (other, self)
        };
        let shared: usize = small.counts.iter()
            .map(|(ch, &n)| n.min(*large.counts.get(ch).unwrap_or(&0))).sum();
        let total = self.total + other.total;
        1.0 - (total - 2 * shared) as f64 / total as f64
    }
}

pub(super) fn compute(
    changes: &[Change], a: &[&[u16]], b: &[&[u16]],
    ah: &[usize], bh: &[usize], budget: &Budget<'_>,
) -> Vec<Mapping> {
    let mut moves = Vec::new();
    let mut excluded = vec![false; changes.len()];
    let mut insertions = Vec::new();
    for (idx, change) in changes.iter().enumerate() {
        let [x, y, u, v] = change.lines;
        if x == y && v - u >= 3 {
            insertions.push((idx, Histogram::of(&b[u..v])));
        }
    }
    for (idx, change) in changes.iter().enumerate() {
        let [x, y, u, v] = change.lines;
        if v != u || y - x < 3 { continue; }
        if !budget.valid() { return Vec::new(); }
        let deletion = Histogram::of(&a[x..y]);
        // A strict comparison preserves JS Set insertion order on ties.
        let mut high = 0.90;
        let mut best = None;
        for (i, (_, candidate)) in insertions.iter().enumerate() {
            if i % 1024 == 0 && !budget.valid() { return Vec::new(); }
            let score = deletion.similarity(candidate);
            if score > high {
                high = score;
                best = Some(i);
            }
        }
        if let Some(i) = best {
            let (target, _) = insertions.remove(i);
            let [_, _, from, to] = changes[target].lines;
            moves.push([x, y, from, to]);
            excluded[idx] = true;
            excluded[target] = true;
        }
    }
    if !budget.valid() { return Vec::new(); }
    let remaining: Vec<_> = changes.iter().zip(excluded)
        .filter_map(|(c, skip)| (!skip).then_some(c.lines)).collect();
    moves.extend(unchanged(&remaining, a, b, ah, bh, budget));

    moves.sort_by_key(|m| m[0]);
    let mut joined: Vec<Mapping> = Vec::new();
    for m in moves {
        if let Some(last) = joined.last_mut()
            && m[0] >= last[1] && m[2] >= last[3]
            && m[0] - last[1] + (m[2] - last[3]) <= 2
        {
            last[1] = m[1];
            last[3] = m[3];
            continue;
        }
        joined.push(m);
    }
    joined.retain(|&[x, y, _, v]| {
        let mut len = y - x - 1; // newline separators
        let mut substantive = 0;
        for line in &a[x..y] {
            let size = trim(line).len();
            len += size;
            substantive += usize::from(size >= 2);
        }
        // Both ends in the very same change imply a local realignment.
        len >= 15 && substantive >= 2 &&
            changes.partition_point(|c| c.lines[0] < y) != changes.partition_point(|c| c.lines[2] < v)
    });
    joined
}

fn unchanged(
    changes: &[Mapping], a: &[&[u16]], b: &[&[u16]],
    ah: &[usize], bh: &[usize], budget: &Budget<'_>,
) -> Vec<Mapping> {
    // The slices are borrowed from the hashed lines. Hash collisions are
    // resolved by equality of all three interned line identifiers.
    let mut index: HashMap<&[usize], Vec<usize>> = HashMap::new();
    for &[x, y, _, _] in changes {
        for (i, key) in ah[x..y].windows(3).enumerate() {
            index.entry(key).or_default().push(x + i);
        }
    }
    if index.is_empty() { return Vec::new(); }
    let mut candidates: Vec<Mapping> = Vec::new();
    for &[_, _, u, v] in changes {
        // Input changes already have increasing starts on both sides.
        let mut previous: Vec<usize> = Vec::new();
        let mut next = Vec::new();
        for (j, key) in bh[u..v].windows(3).enumerate() {
            if !budget.valid() { return Vec::new(); }
            let to = u + j + 3;
            let mut cursor = 0;
            next.clear();
            for &i in index.get(key).into_iter().flatten() {
                // Endpoints are sorted, so a merge scan suffices even for
                // repeated lines. Extending a run retains its original rank.
                while cursor < previous.len() && candidates[previous[cursor]][1] < i + 2 {
                    cursor += 1;
                }
                if cursor < previous.len() && candidates[previous[cursor]][1] == i + 2 {
                    let rank = previous[cursor];
                    candidates[rank][1] += 1;
                    candidates[rank][3] += 1;
                    next.push(rank);
                    cursor += 1;
                } else {
                    // Inputs with many identical triples can create quadratic
                    // storage. Fail the task explicitly instead of truncating.
                    if candidates.len() == crate::MAX_ITEMS {
                        budget.limit_reached.set(true);
                        return Vec::new();
                    }
                    next.push(candidates.len());
                    candidates.push([i, i + 3, to - 3, to]);
                }
            }
            std::mem::swap(&mut previous, &mut next);
        }
    }

    candidates.sort_by_key(|c| std::cmp::Reverse(c[3] - c[2]));
    let mut used_a = vec![false; a.len()];
    let mut used_b = vec![false; b.len()];
    let mut moves = Vec::new();
    for [x, y, u, _] in candidates {
        if !budget.valid() { return Vec::new(); }
        // Intersect the free parts of the original and translated modified
        // ranges. Reserve both sides only when a fragment reaches three lines.
        let mut i = 0;
        while i < y - x {
            if used_a[x + i] || used_b[u + i] {
                i += 1;
                continue;
            }
            let start = i;
            while i < y - x && !used_a[x + i] && !used_b[u + i] { i += 1; }
            if i - start >= 3 {
                used_a[x + start..x + i].fill(true);
                used_b[u + start..u + i].fill(true);
                moves.push([x + start, x + i, u + start, u + i]);
            }
        }
    }
    moves.sort_by_key(|m| m[0]);
    for m in &mut moves {
        let [x, y, u, v] = *m;
        let above_a = changes[changes.partition_point(|c| c[0] <= x) - 1][0];
        let above_b = changes[changes.partition_point(|c| c[2] <= u) - 1][2];
        let below_a = changes[changes.partition_point(|c| c[0] < y) - 1][1];
        let below_b = changes[changes.partition_point(|c| c[2] < v) - 1][3];
        let above = (x - above_a).max(u - above_b);
        let below = (below_a - y).max(below_b - v);
        for off in 1..=above.min(x).min(u) {
            let (i, j) = (x - off, u - off);
            if used_a[i] || used_b[j] || !similar(a[i], b[j], budget) { break; }
            used_a[i] = true;
            used_b[j] = true;
            m[0] = i;
            m[2] = j;
        }
        for off in 0..below.min(a.len() - y).min(b.len() - v) {
            let (i, j) = (y + off, v + off);
            if used_a[i] || used_b[j] || !similar(a[i], b[j], budget) { break; }
            used_a[i] = true;
            used_b[j] = true;
            m[1] = i + 1;
            m[3] = j + 1;
        }
    }
    moves
}

fn similar(a: &[u16], b: &[u16], budget: &Budget<'_>) -> bool {
    if trim(a) == trim(b) { return true; }
    if a.len() > 300 && b.len() > 300 { return false; }
    // Upstream uses Range(1,1,1,line.length), so the final raw UTF-16 code
    // unit is excluded unless already consumed by trimEnd.
    fn sequence(line: &[u16]) -> &[u16] {
        let s = trim(line);
        if !s.is_empty() && line.ends_with(s) { &s[..s.len() - 1] } else { s }
    }
    fn nonspace(s: &[u16]) -> usize {
        s.iter().filter(|&&c| c != 32 && c != 9).count()
    }
    // Preserve upstream's asymmetric bounds: both the denominator loop and
    // SequenceDiff.invert use the untrimmed original line length.
    let longer = if a.len() > b.len() { a } else { &b[..a.len()] };
    let len = nonspace(longer);
    if len <= 10 { return false; }
    let mut start = 0;
    let mut matched = 0;
    for [x, y, _, _] in algorithms::myers(sequence(a), sequence(b), budget).0 {
        matched += nonspace(&a[start..x]);
        start = y;
    }
    matched += nonspace(&a[start..]);
    matched as f64 / len as f64 > 0.6
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::super::sequence::Lines;
    use std::sync::atomic::AtomicBool;

    fn detect(a: &str, b: &str, ranges: &[Mapping]) -> Vec<Mapping> {
        let a: Vec<_> = a.encode_utf16().collect();
        let b: Vec<_> = b.encode_utf16().collect();
        let mut ids = HashMap::new();
        let a = Lines::new(&a, &mut ids);
        let b = Lines::new(&b, &mut ids);
        let changes: Vec<_> = ranges.iter()
            .map(|&lines| Change { lines, inner: Vec::new() }).collect();
        let cancel = AtomicBool::new(false);
        compute(&changes, &a.text, &b.text, &a.hashes, &b.hashes, &Budget::new(0, &cancel))
    }

    const BLOCK: &str = "//begin command\nlet number = 42;\ntest();";

    #[test]
    fn extends_three_matching_lines_in_both_directions() {
        let a = format!("fn go(test) {{\n{BLOCK}\n}}\nunchanged\ndifferent");
        let b = format!("some\nunchanged\nfn go(left) {{\n{BLOCK}\n}}");
        assert_eq!(detect(&a, &b, &[[0, 5, 0, 1], [6, 7, 2, 7]]), [[0, 5, 2, 7]]);
    }

    #[test]
    fn first_equal_histogram_wins() {
        let a = format!("{BLOCK}\nsame\nsame");
        let b = format!("same\n{BLOCK}\nsame\n{BLOCK}");
        assert_eq!(detect(&a, &b, &[[0, 3, 0, 0], [4, 4, 1, 4], [5, 5, 5, 8]]), [[0, 3, 1, 4]]);
    }

    #[test]
    fn suppresses_local_and_tiny_moves() {
        let a = format!("{BLOCK}\nsame");
        let b = format!("same\n{BLOCK}");
        assert!(detect(&a, &b, &[[0, 4, 0, 4]]).is_empty());
        assert!(detect("a\nb\nc\nsame", "same\na\nb\nc", &[[0, 3, 0, 0], [4, 4, 1, 4]]).is_empty());
    }
}
