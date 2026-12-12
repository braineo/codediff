// Adapted from VS Code's LineSequence and LinesSliceCharSequence.
// Copyright Microsoft Corporation. MIT, see LICENSE.txt.
use std::collections::HashMap;

pub(super) trait Sequence {
    type Item: Eq;
    fn elements(&self) -> &[Self::Item];
    fn boundary(&self, i: usize) -> i64;
    fn strong(&self, i: usize, j: usize) -> bool {
        self.elements()[i] == self.elements()[j]
    }
}

// ECMAScript WhiteSpace and LineTerminator: includes BOM, excludes U+0085.
pub(super) fn whitespace(c: u16) -> bool {
    matches!(c, 9..=13 | 32 | 160 | 0x1680 | 0x2000..=0x200a |
        0x2028 | 0x2029 | 0x202f | 0x205f | 0x3000 | 0xfeff)
}

pub(super) fn trim(s: &[u16]) -> &[u16] {
    let start = s.iter().take_while(|&&c| whitespace(c)).count();
    let end = s.len() - s[start..].iter().rev().take_while(|&&c| whitespace(c)).count();
    &s[start..end]
}

pub(super) struct Lines<'a> {
    pub starts: Vec<usize>,
    pub text: Vec<&'a [u16]>,
    pub hashes: Vec<usize>,
}

impl<'a> Lines<'a> {
    pub fn new(doc: &'a [u16], ids: &mut HashMap<&'a [u16], usize>) -> Self {
        let starts = crate::starts(doc);
        let text: Vec<_> = starts.windows(2).map(|w| &doc[w[0]..w[1] - 1]).collect();
        let hashes = text.iter().map(|s| {
            let id = ids.len();
            *ids.entry(trim(s)).or_insert(id)
        }).collect();
        Self { starts, text, hashes }
    }
}

impl Sequence for Lines<'_> {
    type Item = usize;
    fn elements(&self) -> &[usize] { &self.hashes }
    fn boundary(&self, i: usize) -> i64 {
        let indent = |idx| self.text.get(idx).map_or(0, |line: &&[u16]| {
            line.iter().take_while(|&&c| c == 32 || c == 9).count() as i64
        });
        1000 - indent(i.wrapping_sub(1)) - indent(i)
    }
    fn strong(&self, i: usize, j: usize) -> bool {
        self.text[i] == self.text[j]
    }
}

pub(super) struct Chars {
    pub text: Vec<u16>,
    starts: Vec<usize>,
    source: Vec<(usize, usize)>,
}

impl Chars {
    /// The same convention is selected on both sides of a mapping. A change at
    /// EOF with an empty side borrows the preceding newline instead of the next.
    pub fn new(lines: &Lines<'_>, start: usize, end: usize, trailing_lf: bool, leading_lf: bool,
               ignore_trim: bool) -> Self {
        let first = start - usize::from(leading_lf);
        let last = if trailing_lf { end } else { end - 1 };
        let mut result = Self { text: Vec::new(), starts: Vec::new(), source: Vec::new() };
        for i in first..=last {
            let offset = if leading_lf && i == first { lines.text[i].len() } else { 0 };
            let mut s = &lines.text[i][offset..];
            let mut skipped = 0;
            if ignore_trim {
                skipped = s.iter().take_while(|&&c| whitespace(c)).count();
                s = trim(&s[skipped..]);
            }
            result.starts.push(result.text.len());
            result.source.push((lines.starts[i] + offset, skipped));
            if i != last || !trailing_lf {
                result.text.extend_from_slice(s);
            }
            if i != last {
                result.text.push(10);
            }
        }
        result
    }

    fn line(&self, offset: usize) -> usize {
        crate::line(&self.starts, offset)
    }

    pub fn line_count(&self, start: usize, end: usize) -> usize {
        self.line(end) - self.line(start)
    }

    pub fn full_lines(&self, start: usize, end: usize) -> (usize, usize) {
        let lo = self.starts[self.line(start)];
        let i = self.starts.partition_point(|&v| v < end);
        let hi = self.starts.get(i).copied().unwrap_or(self.text.len());
        (lo, hi)
    }

    pub fn translate(&self, start: usize, end: usize) -> (usize, usize) {
        let offset = |pos, left| {
            let i = self.line(pos);
            let local = pos - self.starts[i];
            let (source, skipped) = self.source[i];
            source + local + if local == 0 && left { 0 } else { skipped }
        };
        let finish = offset(end, true);
        (offset(start, false).min(finish), finish)
    }

    pub fn word(&self, idx: usize, subword: bool) -> Option<(usize, usize)> {
        let is_word = |c| matches!(c, 48..=57 | 65..=90 | 97..=122);
        let boundary = |i: usize| subword && matches!(self.text[i], 65..=90);
        if !is_word(*self.text.get(idx)?) {
            return None;
        }
        let (mut start, mut end) = (idx, idx);
        while start > 0 && is_word(self.text[start - 1]) && !boundary(start) {
            start -= 1;
        }
        // Match the upstream sub-word rule even when idx itself is uppercase.
        while end < self.text.len() && is_word(self.text[end]) && !boundary(end) {
            end += 1;
        }
        Some((start, end))
    }
}

#[derive(PartialEq, Eq, Clone, Copy)]
enum Category { Lower, Upper, Number, End, Other, Separator, Space, Cr, Lf }

impl Category {
    fn of(c: Option<&u16>) -> Self {
        match c {
            Some(97..=122) => Self::Lower,
            Some(65..=90) => Self::Upper,
            Some(48..=57) => Self::Number,
            Some(44 | 59) => Self::Separator,
            Some(32 | 9) => Self::Space,
            Some(10) => Self::Lf,
            Some(13) => Self::Cr,
            None => Self::End,
            _ => Self::Other,
        }
    }

    fn score(self) -> i64 {
        match self {
            Self::Lower | Self::Upper | Self::Number => 0,
            Self::End | Self::Cr | Self::Lf => 10,
            Self::Other => 2,
            Self::Separator => 30,
            Self::Space => 3,
        }
    }
}

impl Sequence for Chars {
    type Item = u16;
    fn elements(&self) -> &[u16] { &self.text }
    fn boundary(&self, i: usize) -> i64 {
        use Category::*;
        let prev = Category::of(self.text.get(i.wrapping_sub(1)));
        let next = Category::of(self.text.get(i));
        match (prev, next) {
            (Cr, Lf) => 0,
            (Lf, _) => 150,
            (Lower, Upper) => 11,
            _ => prev.score() + next.score() + 10 * i64::from(prev != next),
        }
    }
}
