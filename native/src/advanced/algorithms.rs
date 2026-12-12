// Adapted from VS Code's dynamicProgrammingDiffing and myersDiffAlgorithm.
// Copyright Microsoft Corporation. MIT, see LICENSE.txt.
use super::{Budget, Span};

/// Trace direction is needed for all cells. Scores and lengths need only
/// the previous row, since they are never used during backtracking.
pub(super) fn dp<T: Eq>(
    a: &[T], b: &[T], score: impl Fn(usize, usize) -> f64, budget: &Budget<'_>,
) -> (Vec<Span>, bool) {
    let (n, m) = (a.len(), b.len());
    if n == 0 || m == 0 {
        return (vec![[0, n, 0, m]], false);
    }
    let mut directions = vec![0u8; n * m];
    let mut row = vec![(0f64, 0usize); m + 1];
    for i in 0..n {
        let mut diagonal = (0., 0);
        for j in 0..m {
            if !budget.valid() {
                return (vec![[0, n, 0, m]], true);
            }
            let left = row[j + 1];
            let up = row[j];
            let along = if a[i] == b[j] {
                diagonal.0 + diagonal.1 as f64 + score(i, j)
            } else {
                -1.
            };
            let (direction, entry) = if along >= left.0 && along >= up.0 {
                (3, (along, diagonal.1 + 1))
            } else if left.0 >= up.0 {
                (1, (left.0, 0))
            } else {
                (2, (up.0, 0))
            };
            directions[i * m + j] = direction;
            row[j + 1] = entry;
            diagonal = left;
        }
    }

    let mut out = Vec::new();
    let (mut x, mut y) = (n, m);
    let (mut end_x, mut end_y) = (x, y);
    while x > 0 && y > 0 {
        match directions[(x - 1) * m + y - 1] {
            3 => {
                if x != end_x || y != end_y {
                    out.push([x, end_x, y, end_y]);
                }
                x -= 1;
                y -= 1;
                (end_x, end_y) = (x, y);
            }
            1 => x -= 1,
            _ => y -= 1,
        }
    }
    if end_x > 0 || end_y > 0 {
        out.push([0, end_x, 0, end_y]);
    }
    out.reverse();
    (out, false)
}

#[derive(Clone, Copy, Default)]
struct Diagonal {
    x: usize,
    path: usize,
}

// Keep path links in an arena instead of recursively dropping a deep chain.
// Frontier storage grows with D, not the size of a very long common prefix.
struct Frontier {
    pos: Vec<Diagonal>,
    neg: Vec<Diagonal>,
}

impl Frontier {
    fn new() -> Self {
        Self { pos: vec![Diagonal::default(); 10], neg: vec![Diagonal::default(); 10] }
    }

    fn get(&self, k: isize) -> Option<Diagonal> {
        if k >= 0 { self.pos.get(k as usize) } else { self.neg.get((!k) as usize) }.copied()
    }

    fn set(&mut self, k: isize, value: Diagonal) {
        let (v, idx) = if k >= 0 {
            (&mut self.pos, k as usize)
        } else {
            (&mut self.neg, (!k) as usize)
        };
        if idx >= v.len() {
            v.resize(2 * v.len(), Diagonal::default());
        }
        v[idx] = value;
    }
}

pub(super) fn myers<T: Eq>(a: &[T], b: &[T], budget: &Budget<'_>) -> (Vec<Span>, bool) {
    let (n, m) = (a.len(), b.len());
    if n == 0 || m == 0 {
        return (vec![[0, n, 0, m]], false);
    }
    let mut frontier = Frontier::new();
    let mut paths = vec![(0usize, 0usize, 0usize, 0usize)];
    let prefix = a.iter().zip(b).take_while(|(x, y)| x == y).count();
    if prefix > 0 {
        paths.push((0, 0, 0, prefix));
        frontier.set(0, Diagonal { x: prefix, path: 1 });
    }
    if prefix == n && n == m {
        return (Vec::new(), false);
    }

    let mut distance = 0;
    let mut path = 'search: loop {
        distance += 1;
        if !budget.valid() {
            return (vec![[0, n, 0, m]], true);
        }
        // Preserve upstream's asymmetric bound and tie-breaking, including
        // using the top path if clamping x to n makes it equal to top.
        let lo = -(distance.min(m + distance % 2) as isize);
        let hi = distance.min(n + distance % 2) as isize;
        for k in (lo..=hi).step_by(2) {
            // When the lower bound is clipped, the parity may change. In
            // FastInt32Array, an out-of-bounds read then yields undefined.
            // Math.max produces NaN and the typed-array write stores zero.
            let top = if k == hi { Some(-1) } else { frontier.get(k + 1).map(|d| d.x as isize) };
            let left = if k == lo { Some(-1) } else { frontier.get(k - 1).map(|d| d.x as isize + 1) };
            let (Some(top), Some(left)) = (top, left) else {
                frontier.set(k, Diagonal::default());
                continue;
            };
            let sx = top.max(left).min(n as isize);
            let sy = sx - k;
            if sy > m as isize || sx < 0 {
                continue;
            }
            let (x, y) = (sx as usize, sy as usize);
            let mut len = 0;
            while x + len < n && y + len < m && a[x + len] == b[y + len] {
                len += 1;
            }
            let mut next = frontier.get(if sx == top { k + 1 } else { k - 1 }).unwrap_or_default().path;
            if len > 0 {
                // Avoid unbounded quadratic growth on pathological inputs.
                if paths.len() >= crate::MAX_ITEMS {
                    budget.limit_reached.set(true);
                    return (vec![[0, n, 0, m]], true);
                }
                paths.push((next, x, y, len));
                next = paths.len() - 1;
            }
            frontier.set(k, Diagonal { x: x + len, path: next });
            if x + len == n && y + len == m {
                break 'search next;
            }
        }
    };

    let mut out = Vec::new();
    let (mut end_x, mut end_y) = (n, m);
    loop {
        let (prev, x, y, len) = paths[path];
        if x + len != end_x || y + len != end_y {
            out.push([x + len, end_x, y + len, end_y]);
        }
        if path == 0 {
            break;
        }
        (end_x, end_y) = (x, y);
        path = prev;
    }
    out.reverse();
    (out, false)
}
