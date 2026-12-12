//! VS Code b761d86e. The line grouping and diff algorithm are ported
//! from Microsoft DefaultLinesDiffComputer and rangeMapping.ts (MIT).
use serde::{Deserialize, Serialize};
use std::sync::atomic::{AtomicBool, Ordering};

mod advanced;
mod jobs;

emacs::plugin_is_GPL_compatible!();

#[emacs::module(name = "codediff-native", mod_in_name = false)]
fn init(_: &emacs::Env) -> emacs::Result<()> { Ok(()) }

pub(crate) const MAX_UNITS: usize = 32 * 1024 * 1024;
pub(crate) const MAX_ITEMS: usize = 4_194_304;

#[derive(Default, Clone, Debug, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct Options {
    pub mode: Option<String>,
    pub moves: bool,
    pub subwords: bool,
    pub timeout: u32,
    pub ignore_trim: bool,
    pub ui: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Change {
    pub lines: [usize; 4],
    pub inner: Vec<[usize; 4]>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Move {
    pub lines: [usize; 4],
    pub changes: Vec<Change>,
}

#[derive(Debug, Default, Clone, PartialEq, Eq, Serialize)]
pub struct Diff {
    pub changes: Vec<Change>,
    pub moves: Vec<Move>,
    pub hit_timeout: bool,
}

/// UTF-16 line starts, followed by a synthetic LF past EOF.
fn starts(text: &[u16]) -> Vec<usize> {
    let mut result = vec![0];
    for (i, &ch) in text.iter().enumerate() {
        if ch == 10 { result.push(i + 1); }
    }
    result.push(text.len() + 1);
    result
}

pub(crate) fn line(index: &[usize], p: usize) -> usize {
    index.partition_point(|&start| start <= p) - 1
}

pub fn group_changes(a: &[u16], b: &[u16], inner: Vec<[usize; 4]>) -> Vec<Change> {
    group_indexed(&starts(a), &starts(b), inner)
}

fn group_indexed(a: &[usize], b: &[usize], inner: Vec<[usize; 4]>) -> Vec<Change> {
    let mut groups: Vec<Change> = Vec::new();
    let mut prev = None;
    for edit @ [i, j, k, l] in inner {
        let (mut a0, mut a1) = (line(a, i), line(a, j) + 1);
        let (mut b0, mut b1) = (line(b, k), line(b, l) + 1);
        if a[a1 - 1] == j && b[b1 - 1] == l {
            a1 -= 1;
            b1 -= 1;
        }
        if i + 1 >= a[a0 + 1] && k + 1 >= b[b0 + 1] && a0 < a1 && b0 < b1 {
            a0 += 1;
            b0 += 1;
        }
        let join = prev.is_some_and(|(x, y)| a0 <= x || b0 <= y);
        prev = Some((a1, b1));
        if join {
            let g = groups.last_mut().unwrap();
            g.lines[1] = g.lines[1].max(a1);
            g.lines[3] = g.lines[3].max(b1);
            g.inner.push(edit);
        } else {
            groups.push(Change { lines: [a0, a1, b0, b1], inner: vec![edit] });
        }
    }
    groups
}

// Emacs points are scalar boundaries. Expand a split surrogate for display,
// retaining the original UTF-16 coordinates in the protocol and oracle.
#[derive(Serialize)]
struct Index {
    lines: Vec<usize>,
    high: Vec<usize>,
}
impl Index {
    fn new(text: &[u16]) -> Self {
        let (mut lines, mut high) = (vec![0], Vec::new());
        for (i, &ch) in text.iter().enumerate() {
            if ch == 10 { lines.push(i + 1 - high.len()); }
            if (0xd800..=0xdbff).contains(&ch) { high.push(i); }
        }
        lines.push(text.len() - high.len());
        Self { lines, high }
    }
}

#[derive(Serialize)]
struct Response {
    #[serde(flatten)]
    diff: Diff,
    #[serde(skip_serializing_if = "Option::is_none")]
    index: Option<[Index; 2]>,
}

fn calculate(a: String, b: String, opts: Options, cancel: &AtomicBool) -> Result<String, String> {
    if a.len().saturating_add(b.len()) > 3 * MAX_UNITS {
        return Err("Comparison exceeds the input limit".into());
    }
    if a.bytes().chain(b.bytes()).filter(|&c| c == 10).count() + 2 > MAX_ITEMS {
        return Err("Comparison exceeds 4,194,304 lines".into());
    }
    let a16: Vec<_> = a.encode_utf16().collect();
    let b16: Vec<_> = b.encode_utf16().collect();
    drop((a, b));
    if a16.len() + b16.len() > MAX_UNITS {
        return Err("Comparison exceeds 32 Mi UTF-16 code units".into());
    }
    if cancel.load(Ordering::Relaxed) { return Err("cancelled".into()); }
    let mut diff = match opts.mode.as_deref().unwrap_or("advanced") {
        "advanced" if opts.ui && a16.is_empty() => {
            let changes = (!b16.is_empty()).then(|| {
                let count = 1 + b16.iter().filter(|&&x| x == 10).count();
                Change { lines: [0, 1, 0, count], inner: vec![[0, 0, 0, b16.len()]] }
            }).into_iter().collect();
            Diff { changes, ..Diff::default() }
        }
        "advanced" => advanced::compute(&a16, &b16, &opts, cancel)?,
        _ => return Err("unknown diff algorithm".into()),
    };
    // diffEditorViewModel.normalizeRangeMapping includes the following LF
    // for pairs of complete lines. It does not rewrite moves or line ranges.
    if opts.ui {
        let bol = |t: &[u16], i: usize| i == 0 || t[i - 1] == 10;
        for h in &mut diff.changes {
            for r in &mut h.inner {
                let [i, j, k, l] = *r;
                if bol(&a16, i) && bol(&b16, k) && (!bol(&a16, j) || !bol(&b16, l))
                    && a16.get(j) == Some(&10) && b16.get(l) == Some(&10) {
                    r[1] += 1;
                    r[3] += 1;
                }
            }
        }
    }
    if cancel.load(Ordering::Relaxed) { return Err("cancelled".into()); }
    let index = opts.ui.then(|| [Index::new(&a16), Index::new(&b16)]);
    serde_json::to_string(&Response { diff, index }).map_err(|e| e.to_string())
}

pub fn run(a: String, b: String, opts: Options, cancel: &AtomicBool) -> String {
    let result = std::panic::catch_unwind(|| calculate(a, b, opts, cancel));
    match result.unwrap_or_else(|_| Err("native diff failed".into())) {
        Ok(json) => json,
        Err(error) => serde_json::json!({ "error": error }).to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_to_advanced_and_rejects_wasm_mode() {
        let cancel = AtomicBool::new(false);
        let ok = run("foo\n".into(), "food\n".into(), Options::default(), &cancel);
        assert!(ok.contains("\"changes\""), "unexpected output: {ok}");
        let err = run(
            "foo\n".into(),
            "food\n".into(),
            Options { mode: Some("advanced-wasm".into()), ..Options::default() },
            &cancel,
        );
        assert!(err.contains("unknown diff algorithm"), "unexpected output: {err}");
    }
}
