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
}
