/// Byte range in one source file.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Span {
    pub lo: u32,
    pub hi: u32,
}

impl Span {
    pub fn new(lo: u32, hi: u32) -> Span {
        Span { lo, hi }
    }
    pub fn to(self, other: Span) -> Span {
        Span { lo: self.lo.min(other.lo), hi: self.hi.max(other.hi) }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diag {
    pub span: Span,
    pub msg: String,
}

/// Starts text whose first line is generated and does not count.
pub const HIDDEN_LINE: u8 = 0x0c;

/// 1-based line and character column of a byte offset.
pub fn line_col(src: &str, off: u32) -> (usize, usize) {
    let mut off = (off as usize).min(src.len());
    while !src.is_char_boundary(off) {
        off -= 1;
    }
    let before = &src[..off];
    let line = before.bytes().filter(|b| *b == b'\n').count() + (src.as_bytes().first() != Some(&HIDDEN_LINE)) as usize;
    let start = before.rfind('\n').map_or(0, |i| i + 1);
    (line, src[start..off].chars().count() + 1)
}

impl Diag {
    pub fn new(span: Span, msg: impl Into<String>) -> Diag {
        Diag { span, msg: msg.into() }
    }
    pub fn render(&self, file: &str, src: &str) -> String {
        let (l, c) = line_col(src, self.span.lo);
        format!("{file}:{l}:{c}: error: {}", self.msg)
    }
    /// The same with the source line and marks under the place.
    pub fn show(&self, file: &str, src: &str) -> String {
        let (l, c) = line_col(src, self.span.lo);
        self.render(file, src) + &excerpt(src, l, c, self.width(src))
    }
    /// How many characters the span covers.
    pub fn width(&self, src: &str) -> usize {
        src.get(self.span.lo as usize..self.span.hi as usize).map_or(1, |s| s.chars().count())
    }
}

/// Line `line` of `src` with marks from column `col` on, on lines of their own.
pub fn excerpt(src: &str, line: usize, col: usize, width: usize) -> String {
    let hidden = src.as_bytes().first() == Some(&HIDDEN_LINE);
    let Some(i) = (if hidden { Some(line) } else { line.checked_sub(1) }) else { return String::new() };
    let Some(text) = src.lines().nth(i).filter(|t| !t.trim().is_empty() && !(hidden && i == 0)) else {
        return String::new();
    };
    // Tabs would put the marks in the wrong place.
    let text = text.replace('\t', " ");
    let left = text.chars().count().saturating_sub(col - 1);
    let gap = " ".repeat(line.to_string().len());
    let marks = " ".repeat(col - 1) + &"^".repeat(width.clamp(1, left.max(1)));
    format!("\n{gap} |\n{line} | {}\n{gap} | {marks}", text.trim_end())
}
