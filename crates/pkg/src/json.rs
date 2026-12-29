//! Just enough JSON to read Hackage's metadata.

#[derive(Debug, Clone, PartialEq)]
pub enum Json {
    Null,
    Bool(bool),
    Num(f64),
    Str(String),
    List(Vec<Json>),
    Obj(Vec<(String, Json)>),
}

impl Json {
    pub fn parse(s: &str) -> Result<Json, String> {
        let mut p = P { s: s.as_bytes(), i: 0, depth: 0 };
        let v = p.value()?;
        p.space();
        if p.i == p.s.len() { Ok(v) } else { Err(format!("unexpected text after JSON at byte {}", p.i)) }
    }
    pub fn get(&self, k: &str) -> Option<&Json> {
        match self {
            Json::Obj(o) => o.iter().find(|(n, _)| n == k).map(|(_, v)| v),
            _ => None,
        }
    }
    pub fn str(&self) -> Option<&str> {
        if let Json::Str(s) = self { Some(s) } else { None }
    }
    pub fn entries(&self) -> &[(String, Json)] {
        if let Json::Obj(o) = self { o } else { &[] }
    }
}

struct P<'a> {
    s: &'a [u8],
    i: usize,
    depth: u32,
}

impl P<'_> {
    fn err<T>(&self, m: &str) -> Result<T, String> {
        Err(format!("bad JSON at byte {}: {m}", self.i))
    }
    fn space(&mut self) {
        while self.s.get(self.i).is_some_and(|c| c.is_ascii_whitespace()) {
            self.i += 1;
        }
    }
    fn eat(&mut self, c: u8) -> bool {
        self.space();
        let yes = self.s.get(self.i) == Some(&c);
        self.i += yes as usize;
        yes
    }
    fn word(&mut self, w: &str, v: Json) -> Result<Json, String> {
        if self.s[self.i..].starts_with(w.as_bytes()) {
            self.i += w.len();
            return Ok(v);
        }
        self.err("unknown word")
    }
    fn value(&mut self) -> Result<Json, String> {
        self.space();
        self.depth += 1;
        if self.depth > 64 {
            return self.err("nested too deeply");
        }
        let v = match self.s.get(self.i) {
            Some(b'{') => {
                self.i += 1;
                let mut o = Vec::new();
                while !self.eat(b'}') {
                    if !o.is_empty() && !self.eat(b',') {
                        return self.err("expected `,'");
                    }
                    self.space();
                    let k = self.string()?;
                    if !self.eat(b':') {
                        return self.err("expected `:'");
                    }
                    o.push((k, self.value()?));
                }
                Json::Obj(o)
            }
            Some(b'[') => {
                self.i += 1;
                let mut l = Vec::new();
                while !self.eat(b']') {
                    if !l.is_empty() && !self.eat(b',') {
                        return self.err("expected `,'");
                    }
                    l.push(self.value()?);
                }
                Json::List(l)
            }
            Some(b'"') => Json::Str(self.string()?),
            Some(b't') => self.word("true", Json::Bool(true))?,
            Some(b'f') => self.word("false", Json::Bool(false))?,
            Some(b'n') => self.word("null", Json::Null)?,
            Some(b'-' | b'0'..=b'9') => {
                let start = self.i;
                while self.s.get(self.i).is_some_and(|c| matches!(c, b'-' | b'+' | b'.' | b'e' | b'E' | b'0'..=b'9')) {
                    self.i += 1;
                }
                let t = std::str::from_utf8(&self.s[start..self.i]).unwrap();
                match t.parse() {
                    Ok(n) => Json::Num(n),
                    Err(_) => return self.err("bad number"),
                }
            }
            _ => return self.err("expected a value"),
        };
        self.depth -= 1;
        Ok(v)
    }
    fn string(&mut self) -> Result<String, String> {
        if self.s.get(self.i) != Some(&b'"') {
            return self.err("expected a string");
        }
        self.i += 1;
        let mut out = Vec::new();
        loop {
            let Some(&c) = self.s.get(self.i) else { return self.err("unterminated string") };
            self.i += 1;
            match c {
                b'"' => return String::from_utf8(out).or_else(|_| self.err("not UTF-8")),
                b'\\' => {
                    let Some(&e) = self.s.get(self.i) else { return self.err("unterminated string") };
                    self.i += 1;
                    match e {
                        b'n' => out.push(b'\n'),
                        b't' => out.push(b'\t'),
                        b'r' => out.push(b'\r'),
                        b'b' => out.push(8),
                        b'f' => out.push(12),
                        b'u' => {
                            let mut n = self.hex4()?;
                            if (0xd800..0xdc00).contains(&n) && self.s[self.i..].starts_with(b"\\u") {
                                self.i += 2;
                                n = 0x10000 + ((n - 0xd800) << 10) + self.hex4()?.wrapping_sub(0xdc00);
                            }
                            let c = char::from_u32(n).unwrap_or('\u{fffd}');
                            out.extend(c.encode_utf8(&mut [0; 4]).bytes());
                        }
                        c => out.push(c),
                    }
                }
                c => out.push(c),
            }
        }
    }
    fn hex4(&mut self) -> Result<u32, String> {
        let h = self.s.get(self.i..self.i + 4).and_then(|h| std::str::from_utf8(h).ok());
        let Some(n) = h.and_then(|h| u32::from_str_radix(h, 16).ok()) else { return self.err("bad escape") };
        self.i += 4;
        Ok(n)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn reads() {
        let j = Json::parse(r#"{"a":[1,-2.5e1,true,null],"b":{"c":"x\"\u00e9\ud83d\ude00"}}"#).unwrap();
        assert_eq!(j.get("b").unwrap().get("c").unwrap().str(), Some("x\"é😀"));
        assert!(Json::parse("{\"a\":1").is_err());
        assert!(Json::parse(&"[".repeat(1000)).is_err());
    }
}
