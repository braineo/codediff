//! Rust port of VS Code's built-in advanced diff, b761d86e2cfb74b72d397567fe525000887c1e76.
//! Copyright Microsoft Corporation. MIT, see advanced/LICENSE.txt.
//! Coordinates in Span are [a_start, a_end, b_start, b_end), in lines or
//! UTF-16 code units as determined by the sequence.
use crate::{Change, Diff, Move, Options, group_indexed};
use std::cell::Cell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

mod algorithms;
mod heuristics;
mod moves;
mod line_weight;
mod sequence;
use sequence::{Chars, Lines, trim};

type Span = [usize; 4];

struct Budget<'a> {
    cancel: &'a AtomicBool,
    deadline: Option<Instant>,
    limit_reached: Cell<bool>,
}

impl<'a> Budget<'a> {
    fn new(millis: u32, cancel: &'a AtomicBool) -> Self {
        let deadline = (millis > 0).then(|| Instant::now() + Duration::from_millis(millis.into()));
        Self { cancel, deadline, limit_reached: Cell::new(false) }
    }

    fn valid(&self) -> bool {
        !self.cancel.load(Ordering::Relaxed) && !self.limit_reached.get() &&
            self.deadline.is_none_or(|t| Instant::now() < t)
    }

    fn check(&self) -> Result<(), String> {
        if self.cancel.load(Ordering::Relaxed) {
            return Err("cancelled".into());
        }
        if self.limit_reached.get() {
            return Err("advanced diff memory limit exceeded".into());
        }
        Ok(())
    }
}

fn line_diff(a: &Lines<'_>, b: &Lines<'_>, budget: &Budget<'_>) -> (Vec<Span>, bool) {
    let (diffs, timeout) = if a.text.len() + b.text.len() < 1700 {
        let weights: Vec<_> = b.text.iter().map(|s| line_weight::line_weight(s.len())).collect();
        algorithms::dp(&a.hashes, &b.hashes, |i, j| {
            if a.text[i] == b.text[j] { weights[j] } else { 0.99 }
        }, budget)
    } else {
        algorithms::myers(&a.hashes, &b.hashes, budget)
    };
    let diffs = heuristics::optimize(a, b, diffs);
    (heuristics::short_lines(a, diffs), timeout)
}

fn refine(
    a: &Lines<'_>, b: &Lines<'_>, [i, j, k, l]: Span, opts: &Options, budget: &Budget<'_>,
    out: &mut Vec<Span>,
) -> Result<bool, String> {
    budget.check()?;
    let tail = j < a.text.len() && l < b.text.len();
    let head = !tail && (i == j || k == l);
    if head && (i == 0 || k == 0) {
        return Err("invalid EOF line mapping".into());
    }
    let x = Chars::new(a, i, j, tail, head, opts.ignore_trim);
    let y = Chars::new(b, k, l, tail, head, opts.ignore_trim);
    let (diffs, timeout) = if x.text.len() + y.text.len() < 500 {
        algorithms::dp(&x.text, &y.text, |_, _| 1., budget)
    } else {
        algorithms::myers(&x.text, &y.text, budget)
    };
    budget.check()?;
    let diffs = heuristics::optimize(&x, &y, diffs);
    let mut diffs = heuristics::words(&x, &y, diffs, false);
    if opts.subwords {
        diffs = heuristics::words(&x, &y, diffs, true);
    }
    for [lo, hi, lo2, hi2] in heuristics::short_text(&x, &y, diffs) {
        let (s, e) = x.translate(lo, hi);
        let (s2, e2) = y.translate(lo2, hi2);
        out.push([s, e, s2, e2]);
    }
    Ok(timeout)
}

pub fn compute(a: &[u16], b: &[u16], opts: &Options, cancel: &AtomicBool) -> Result<Diff, String> {
    let budget = Budget::new(opts.timeout, cancel);
    budget.check()?;
    if a == b && !a.contains(&10) {
        return Ok(Diff::default());
    }
    if a.is_empty() || b.is_empty() {
        let lines = [0, crate::starts(a).len() - 1, 0, crate::starts(b).len() - 1];
        let inner = vec![[0, a.len(), 0, b.len()]];
        return Ok(Diff { changes: vec![Change { lines, inner }], ..Diff::default() });
    }

    let mut hashes = HashMap::new();
    let a = Lines::new(a, &mut hashes);
    let b = Lines::new(b, &mut hashes);
    drop(hashes);
    let (diffs, mut hit_timeout) = line_diff(&a, &b, &budget);
    budget.check()?;
    let mut inner = Vec::new();
    let (mut x, mut y) = (0, 0);
    // A final sentinel gap includes whitespace changes after the last line edit.
    for next in diffs.into_iter().map(Some).chain([None]) {
        if !opts.ignore_trim {
            let limit = next.map_or(a.text.len(), |d| d[0]);
            while x < limit {
                if a.text[x] != b.text[y] {
                    hit_timeout |= refine(&a, &b, [x, x+1, y, y+1], opts, &budget, &mut inner)?;
                }
                x += 1;
                y += 1;
            }
        }
        if let Some(d) = next {
            (x, y) = (d[1], d[3]);
            hit_timeout |= refine(&a, &b, d, opts, &budget, &mut inner)?;
        }
    }
    let changes = group_indexed(&a.starts, &b.starts, inner);
    let mut moves = Vec::new();
    if opts.moves {
        let found = moves::compute(&changes, &a.text, &b.text, &a.hashes, &b.hashes, &budget);
        for lines in found {
            let mut inner = Vec::new();
            // VS Code does not OR move refinement timeouts into hitTimeout.
            refine(&a, &b, lines, opts, &budget, &mut inner)?;
            moves.push(Move { lines, changes: group_indexed(&a.starts, &b.starts, inner) });
        }
    }
    budget.check()?;
    Ok(Diff { changes, moves, hit_timeout })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn diff(a: &str, b: &str, ignore_trim: bool) -> Diff {
        compute(&a.encode_utf16().collect::<Vec<_>>(), &b.encode_utf16().collect::<Vec<_>>(),
            &Options { ignore_trim, ..Options::default() }, &AtomicBool::new(false)).unwrap()
    }

    #[test]
    fn js_line_weight_rounding() {
        assert_eq!(line_weight::line_weight(0), 0.1);
        assert_eq!(line_weight::line_weight(2), 2.0986122886681096);
        assert_eq!(line_weight::line_weight(13), 3.639057329615259);
        assert_eq!(line_weight::line_weight(195), 6.278114659230517);
    }

    #[test]
    fn asymmetric_myers_frontier() {
        let left = "\na\n".repeat(361) + "BA😀a";
        let right = "\na\n".repeat(194) + "BA😃\taDc;\t$";
        let result = diff(&left, &right, false);
        assert_eq!(result.changes, vec![Change {
            lines: [388,723,388,389],
            inner: vec![[582,1088,582,593]],
        }]);
    }

    #[test]
    fn empty_input_and_final_newline() {
        assert!(diff("", "", false).changes.is_empty());
        assert_eq!(diff("", "😀\n", true).changes, vec![Change {
            lines: [0,1,0,2], inner: vec![[0,0,0,3]],
        }]);
        assert_eq!(diff("😀", "😀\n", false).changes, vec![Change {
            lines: [1,1,1,2], inner: vec![[2,2,2,3]],
        }]);
    }

    #[test]
    fn js_trim_and_cancellation() {
        assert!(diff("\u{feff}abc\n\t", "abc \n", true).changes.is_empty());
        assert!(!diff("\u{85}abc", "abc", true).changes.is_empty());
        assert!(compute(&[], &[], &Options::default(), &AtomicBool::new(true)).is_err());
    }

    /// Manual release timing benchmark. Excludes UTF-16 encoding and Emacs I/O.
    #[test]
    #[ignore]
    fn advanced_timing() {
        let cancel = AtomicBool::new(false);
        for n in [200, 800, 1000, 10_000, 100_000, 500_000] {
            let mut a = Vec::new();
            for i in 0..n {
                a.extend(format!("{i}: common line\n").encode_utf16());
            }
            let mut b = a.clone();
            b[0] = b'X' as u16;
            let mut times = [Duration::ZERO; 3];
            for time in &mut times {
                let start = Instant::now();
                let result = compute(&a, &b, &Options::default(), &cancel).unwrap();
                *time = start.elapsed();
                assert_eq!(result.changes.len(), 1);
                assert!(!result.hit_timeout);
            }
            times.sort();
            eprintln!("{n} lines, {} total units, median {:?}", a.len() + b.len(), times[1]);
        }
    }
}
