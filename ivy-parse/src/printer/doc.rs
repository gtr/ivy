//! A Wadler-style pretty-printing document and its renderer
//! https://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf

use std::rc::Rc;

const INDENT: usize = 4;

#[derive(Clone)]
pub(super) enum Doc {
    Text(String),
    /// A space when its group is flat; a line break when it breaks
    Line,
    /// Like `Line` but nothing when flat
    SoftLine,
    HardLine,
    /// A line break the author wrote and the printer keeps; when measured, its group doesn't fit flat, the same as
    /// when the group breaks for width, so both lay out alike
    KeptLine,
    /// A line break that leaves one empty line; the others never do
    BlankLine,
    /// Appended to the last line that has code
    TrailingComment(String),
    Nest(Box<Doc>),
    Group(Box<Doc>),
    Concat(Vec<Doc>),
    /// The first layout if its first line fits, else the second
    Choice(Box<Doc>, Box<Doc>),
    /// What follows a `=` or `=>`: on the same line if its first line fits there, else indented on the next line
    /// if it fits there, else on the same line, broken
    Hang(Box<Doc>),
    /// A part of both layouts of a `Choice`, kept once so nested choices don't grow exponentially
    Shared(Rc<Doc>),
}

pub(super) fn text(s: impl Into<String>) -> Doc {
    Doc::Text(s.into())
}

pub(super) fn nest(doc: Doc) -> Doc {
    Doc::Nest(Box::new(doc))
}

pub(super) fn group(doc: Doc) -> Doc {
    Doc::Group(Box::new(doc))
}

pub(super) fn shared(doc: Doc) -> Doc {
    Doc::Shared(Rc::new(doc))
}

pub(super) fn concat(docs: impl IntoIterator<Item = Doc>) -> Doc {
    Doc::Concat(docs.into_iter().collect())
}

#[derive(Clone, Copy, PartialEq)]
enum Mode {
    Flat,
    Break,
}

pub(super) fn render(doc: &Doc, width: usize) -> String {
    let mut out = String::new();
    let mut column = 0;
    let mut stack = vec![(0, Mode::Break, doc)];

    while let Some((indent, mode, doc)) = stack.pop() {
        match doc {
            Doc::Text(s) => {
                out.push_str(s);
                column = match s.rfind('\n') {
                    Some(newline) => s[newline + 1..].chars().count(),
                    None => column + s.chars().count(),
                };
            }
            Doc::Line if mode == Mode::Flat => {
                out.push(' ');
                column += 1;
            }
            Doc::SoftLine if mode == Mode::Flat => {}
            Doc::Line | Doc::SoftLine | Doc::HardLine | Doc::KeptLine | Doc::BlankLine => {
                out.truncate(out.trim_end_matches(' ').len());
                if !line_is_blank(&out) {
                    out.push('\n');
                }
                if matches!(doc, Doc::BlankLine) {
                    out.push('\n');
                }
                out.push_str(&" ".repeat(indent));
                column = indent;
            }
            Doc::TrailingComment(s) => out.insert_str(out.trim_end().len(), s),
            Doc::Nest(inner) => stack.push((indent + INDENT, mode, inner)),
            Doc::Shared(inner) => stack.push((indent, mode, inner)),
            Doc::Group(inner) => {
                let mode = if mode == Mode::Flat || fits(width.saturating_sub(column), inner, &stack, Measure::Flat) {
                    Mode::Flat
                } else {
                    Mode::Break
                };
                stack.push((indent, mode, inner));
            }
            Doc::Concat(docs) => stack.extend(docs.iter().rev().map(|doc| (indent, mode, doc))),
            Doc::Choice(first, second) => {
                let chosen = if fits(width.saturating_sub(column), first, &stack, Measure::FirstLine) {
                    first
                } else {
                    second
                };
                stack.push((indent, mode, chosen));
            }
            Doc::Hang(body) => {
                let next_line = indent + INDENT;
                let here = fits(width.saturating_sub(column + 1), body, &stack, Measure::FirstLine);
                if mode == Mode::Flat
                    || here
                    || !fits(width.saturating_sub(next_line), body, &stack, Measure::FirstLine)
                {
                    out.push(' ');
                    column += 1;
                    stack.push((indent, mode, body));
                } else {
                    out.truncate(out.trim_end_matches(' ').len());
                    out.push('\n');
                    out.push_str(&" ".repeat(next_line));
                    column = next_line;
                    stack.push((next_line, mode, body));
                }
            }
        }
    }
    out
}

fn line_is_blank(out: &str) -> bool {
    out[out.rfind('\n').map_or(0, |newline| newline + 1)..]
        .trim()
        .is_empty()
}

#[derive(Clone, Copy, PartialEq)]
enum Measure {
    /// All of it on one line
    Flat,
    /// Up to the end of its first line laid out as `render` would with every group on that line flat
    FirstLine,
}

/// Whether `next` and whatever follows it up to the next newline fit in `remaining` columns
fn fits(remaining: usize, next: &Doc, rest: &[(usize, Mode, &Doc)], measure: Measure) -> bool {
    let mode = match measure {
        Measure::Flat => Mode::Flat,
        Measure::FirstLine => Mode::Break,
    };
    fits_from(remaining, vec![(mode, false, next)], rest, measure)
}

/// Like `fits`; each pending entry says whether it comes from `rest`
fn fits_from<'a>(
    mut remaining: usize,
    mut pending: Vec<(Mode, bool, &'a Doc)>,
    mut rest: &[(usize, Mode, &'a Doc)],
    measure: Measure,
) -> bool {
    loop {
        let (mode, from_rest, doc) = match pending.pop() {
            Some(item) => item,
            None => match rest.split_last() {
                Some((&(_, mode, doc), before)) => {
                    rest = before;
                    (mode, true, doc)
                }
                None => return true,
            },
        };
        match doc {
            Doc::Text(s) => {
                if s.contains('\n') {
                    return mode == Mode::Break;
                }
                match remaining.checked_sub(s.chars().count()) {
                    Some(left) => remaining = left,
                    None => return false,
                }
            }
            Doc::Line | Doc::SoftLine if mode == Mode::Break => return true,
            Doc::Line | Doc::Hang(_) if remaining == 0 => return false,
            Doc::Line => remaining -= 1,
            Doc::SoftLine => {}
            Doc::HardLine | Doc::KeptLine | Doc::BlankLine | Doc::TrailingComment(_) => return mode == Mode::Break,
            Doc::Group(inner) if mode == Mode::Break && !from_rest && measure == Measure::FirstLine => {
                let mut flat = pending.clone();
                flat.push((Mode::Flat, false, inner));
                if !fits_from(remaining, flat, rest, Measure::Flat) {
                    return false;
                }
                pending.push((Mode::Flat, false, inner));
            }
            Doc::Choice(first, second) if !from_rest && measure == Measure::FirstLine => {
                let mut attempt: Vec<_> = pending.iter().map(|&(mode, _, doc)| (mode, true, doc)).collect();
                attempt.push((mode, false, first));
                let chosen = if fits_from(remaining, attempt, rest, measure) {
                    first
                } else {
                    second
                };
                pending.push((mode, false, chosen));
            }
            Doc::Group(inner) | Doc::Nest(inner) => pending.push((mode, from_rest, inner)),
            Doc::Shared(inner) => pending.push((mode, from_rest, inner)),
            Doc::Concat(docs) => pending.extend(docs.iter().rev().map(|doc| (mode, from_rest, doc))),
            Doc::Choice(first, _) => pending.push((mode, from_rest, first)),
            Doc::Hang(body) => {
                remaining -= 1;
                pending.push((mode, from_rest, body));
            }
        }
    }
}
