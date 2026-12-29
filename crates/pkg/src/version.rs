//! Package versions and version ranges as `.cabal` files write them.
use std::fmt;

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Version(pub Vec<u64>);

impl Version {
    /// `1.2.3`, also with an old-style `-tag` behind it, which has no meaning.
    pub fn parse(s: &str) -> Option<Version> {
        let s = s.split('-').next().unwrap();
        let part = |p: &str| if p.bytes().all(|c| c.is_ascii_digit()) { p.parse().ok() } else { None };
        s.split('.').map(part).collect::<Option<Vec<u64>>>().map(Version)
    }
    /// The first version after all `self.*`.
    fn bump(&self) -> Version {
        let mut v = self.0.clone();
        *v.last_mut().unwrap() += 1;
        Version(v)
    }
    /// The first version that the Package Versioning Policy lets break `self`.
    fn next_major(&self) -> Version {
        let a = self.0[0];
        Version(vec![a, self.0.get(1).copied().unwrap_or(0) + 1])
    }
}

impl fmt::Display for Version {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let s: Vec<String> = self.0.iter().map(u64::to_string).collect();
        f.write_str(&s.join("."))
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum Range {
    Any,
    None,
    Eq(Version),
    /// `== 1.2.*`
    Wild(Version),
    /// `^>= 1.2.3`
    Major(Version),
    Lt(Version),
    Le(Version),
    Gt(Version),
    Ge(Version),
    And(Box<Range>, Box<Range>),
    Or(Box<Range>, Box<Range>),
}

impl Range {
    pub fn has(&self, v: &Version) -> bool {
        match self {
            Range::Any => true,
            Range::None => false,
            Range::Eq(w) => v == w,
            Range::Wild(w) => v >= w && *v < w.bump(),
            Range::Major(w) => v >= w && *v < w.next_major(),
            Range::Lt(w) => v < w,
            Range::Le(w) => v <= w,
            Range::Gt(w) => v > w,
            Range::Ge(w) => v >= w,
            Range::And(a, b) => a.has(v) && b.has(v),
            Range::Or(a, b) => a.has(v) || b.has(v),
        }
    }

    /// The same without upper bounds.
    pub fn newer(&self) -> Range {
        let two = |a: &Range, b: &Range| (Box::new(a.newer()), Box::new(b.newer()));
        match self {
            Range::Lt(_) | Range::Le(_) => Range::Any,
            Range::Eq(v) | Range::Wild(v) | Range::Major(v) => Range::Ge(v.clone()),
            Range::And(a, b) => match two(a, b) {
                (a, b) if *a == Range::Any => *b,
                (a, b) if *b == Range::Any => *a,
                (a, b) => Range::And(a, b),
            },
            Range::Or(a, b) => {
                let (a, b) = two(a, b);
                Range::Or(a, b)
            }
            r => r.clone(),
        }
    }

    pub fn parse(s: &str) -> Result<Range, String> {
        let mut p = P { s, i: 0, depth: 0 };
        p.space();
        if p.i == s.len() {
            return Ok(Range::Any);
        }
        let r = p.or()?;
        if p.i < s.len() { Err(p.bad()) } else { Ok(r) }
    }
}

impl fmt::Display for Range {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Range::Any => write!(f, ">=0"),
            Range::None => write!(f, "<0"),
            Range::Eq(v) => write!(f, "=={v}"),
            Range::Wild(v) => write!(f, "=={v}.*"),
            Range::Major(v) => write!(f, "^>={v}"),
            Range::Lt(v) => write!(f, "<{v}"),
            Range::Le(v) => write!(f, "<={v}"),
            Range::Gt(v) => write!(f, ">{v}"),
            Range::Ge(v) => write!(f, ">={v}"),
            Range::And(a, b) => {
                let side = |r: &Range| if matches!(r, Range::Or(..)) { format!("({r})") } else { r.to_string() };
                write!(f, "{} && {}", side(a), side(b))
            }
            Range::Or(a, b) => write!(f, "{a} || {b}"),
        }
    }
}

struct P<'a> {
    s: &'a str,
    i: usize,
    depth: u32,
}

impl P<'_> {
    fn bad(&self) -> String {
        format!("cannot understand the version range `{}'", self.s.trim())
    }
    fn space(&mut self) {
        let r = &self.s[self.i..];
        self.i += r.len() - r.trim_start().len();
    }
    fn eat(&mut self, t: &str) -> bool {
        self.space();
        let yes = self.s[self.i..].starts_with(t);
        self.i += if yes { t.len() } else { 0 };
        self.space();
        yes
    }
    fn or(&mut self) -> Result<Range, String> {
        let mut a = self.and()?;
        while self.eat("||") {
            a = Range::Or(Box::new(a), Box::new(self.and()?));
        }
        Ok(a)
    }
    fn and(&mut self) -> Result<Range, String> {
        let mut a = self.atom()?;
        while self.eat("&&") {
            a = Range::And(Box::new(a), Box::new(self.atom()?));
        }
        Ok(a)
    }
    fn atom(&mut self) -> Result<Range, String> {
        if self.eat("(") {
            self.depth += 1;
            if self.depth > 100 {
                return Err(self.bad());
            }
            let r = self.or()?;
            self.depth -= 1;
            return if self.eat(")") { Ok(r) } else { Err(self.bad()) };
        }
        if self.eat("-any") {
            return Ok(Range::Any);
        }
        if self.eat("-none") {
            return Ok(Range::None);
        }
        if self.eat("*") {
            return Ok(Range::Any);
        }
        for op in ["==", "^>=", "<=", ">=", "<", ">"] {
            if !self.eat(op) {
                continue;
            }
            if matches!(op, "==" | "^>=") && self.eat("{") {
                let mut r = Range::None;
                loop {
                    let v = self.version(op)?;
                    r = if r == Range::None { v } else { Range::Or(Box::new(r), Box::new(v)) };
                    if self.eat("}") {
                        return Ok(r);
                    }
                    if !self.eat(",") {
                        return Err(self.bad());
                    }
                }
            }
            return self.version(op);
        }
        Err(self.bad())
    }
    fn version(&mut self, op: &str) -> Result<Range, String> {
        let r = &self.s[self.i..];
        let n = r.find(|c: char| !c.is_ascii_alphanumeric() && c != '.' && c != '-' && c != '*').unwrap_or(r.len());
        let t = &r[..n];
        self.i += n;
        self.space();
        if op == "==" {
            if t == "*" {
                return Ok(Range::Any);
            }
            if let Some(w) = t.strip_suffix(".*") {
                return Version::parse(w).map(Range::Wild).ok_or_else(|| self.bad());
            }
        }
        let v = Version::parse(t).ok_or_else(|| self.bad())?;
        Ok(match op {
            "==" => Range::Eq(v),
            "^>=" => Range::Major(v),
            "<=" => Range::Le(v),
            ">=" => Range::Ge(v),
            "<" => Range::Lt(v),
            _ => Range::Gt(v),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn has(r: &str, v: &str) -> bool {
        Range::parse(r).unwrap().has(&Version::parse(v).unwrap())
    }
    #[test]
    fn ranges() {
        assert!(has("", "1"));
        assert!(has(">=4.7 && <5", "4.20.2.0"));
        assert!(!has(">=4.7 && <5", "5"));
        assert!(has("== 1.2.*", "1.2") && has("==1.2.*", "1.2.9.1") && !has("==1.2.*", "1.3"));
        assert!(has("^>=1.2.3", "1.2.4") && !has("^>=1.2.3", "1.3") && !has("^>= 1.2.3", "1.2.2"));
        assert!(has("^>=2", "2.0.5") && !has("^>=2", "2.1"));
        assert_eq!(Range::parse(">=4.7 && <5").unwrap().newer(), Range::parse(">=4.7").unwrap());
        assert_eq!(Range::parse("^>=1.2 || ==1.3.*").unwrap().newer(), Range::parse(">=1.2 || >=1.3").unwrap());
        assert!(has("^>= { 1.1, 2.3.4 }", "2.3.5") && !has("^>= { 1.1, 2.3.4 }", "2.2"));
        assert!(has("(<1 || >2) && -any", "3") && !has("<1||>2", "1.5"));
        assert!(!has("==1.2", "1.2.0"), "1.2 and 1.2.0 are different versions");
        assert!(Range::parse(">= x").is_err() && Range::parse(">=1 <2").is_err());
        let r = Range::parse("(<1 || ==2.*) && ^>=2.1").unwrap();
        assert_eq!(Range::parse(&r.to_string()).unwrap(), r);
    }
}
