//! Reads what clang prints with `-ast-dump=json`. Files and lines are only
//! printed when they differ from the last ones, so everything is read in order.
use std::rc::Rc;

#[derive(Clone, Debug, Default)]
pub struct Loc {
    pub file: Rc<str>,
    pub line: u32,
    pub col: u32,
    pub offset: usize,
    pub len: usize,
}

#[derive(Debug, Default)]
pub struct Node {
    pub id: String,
    pub kind: String,
    pub name: String,
    /// As written, and without typedefs if that is different.
    pub ty: String,
    pub value: Option<String>,
    pub storage: String,
    pub tag: String,
    pub fixed: String,
    /// The struct or enum that a typedef defines on the way.
    pub owns: String,
    pub complete: bool,
    pub variadic: bool,
    pub inline: bool,
    pub bitfield: bool,
    pub implicit: bool,
    pub invalid: bool,
    pub loc: Loc,
    pub begin: Loc,
    pub end: Loc,
    pub inner: Vec<Node>,
}

pub struct Reader<'a> {
    s: &'a [u8],
    i: usize,
    file: Rc<str>,
    line: u32,
}

type Res<T> = Result<T, String>;

impl<'a> Reader<'a> {
    pub fn new(s: &'a str) -> Reader<'a> {
        Reader { s: s.as_bytes(), i: 0, file: "".into(), line: 0 }
    }
    /// The next of several values, one after the other.
    pub fn next(&mut self) -> Res<Option<Node>> {
        self.space();
        if self.i == self.s.len() { Ok(None) } else { self.node().map(Some) }
    }

    fn bad<T>(&self) -> Res<T> {
        Err(format!("clang printed something unexpected at byte {}", self.i))
    }
    fn space(&mut self) {
        while self.s.get(self.i).is_some_and(|c| c.is_ascii_whitespace()) {
            self.i += 1;
        }
    }
    fn at(&mut self, c: u8) -> bool {
        self.space();
        self.s.get(self.i) == Some(&c)
    }
    fn eat(&mut self, c: u8) -> bool {
        let y = self.at(c);
        self.i += y as usize;
        y
    }
    fn expect(&mut self, c: u8) -> Res<()> {
        if self.eat(c) { Ok(()) } else { self.bad() }
    }
    fn string(&mut self) -> Res<String> {
        self.expect(b'"')?;
        let mut out = Vec::new();
        loop {
            let from = self.i;
            while !matches!(self.s.get(self.i), None | Some(b'"' | b'\\')) {
                self.i += 1;
            }
            out.extend_from_slice(&self.s[from..self.i]);
            match self.s.get(self.i) {
                Some(b'"') => break,
                None => return self.bad(),
                _ => {}
            }
            let c = *self.s.get(self.i + 1).ok_or("a string without end")?;
            self.i += 2;
            match c {
                b'n' => out.push(b'\n'),
                b't' => out.push(b'\t'),
                b'r' => out.push(b'\r'),
                b'u' => {
                    let h = self.s.get(self.i..self.i + 4).and_then(|h| std::str::from_utf8(h).ok()).and_then(|h| u32::from_str_radix(h, 16).ok());
                    let c = char::from_u32(h.ok_or("a bad escape")?).unwrap_or('\u{fffd}');
                    out.extend(c.to_string().bytes());
                    self.i += 4;
                }
                c => out.push(c),
            }
        }
        self.i += 1;
        Ok(String::from_utf8_lossy(&out).into_owned())
    }
    fn skip_string(&mut self) -> Res<()> {
        self.expect(b'"')?;
        while let Some(c) = self.s.get(self.i) {
            self.i += if *c == b'\\' { 2 } else { 1 };
            if *c == b'"' {
                return Ok(());
            }
        }
        self.bad()
    }
    /// Calls `f` for each key; it reads the value.
    fn object(&mut self, mut f: impl FnMut(&mut Self, &str) -> Res<()>) -> Res<()> {
        self.expect(b'{')?;
        while !self.eat(b'}') {
            self.expect(b'"')?;
            let from = self.i;
            while self.s.get(self.i).is_some_and(|c| *c != b'"') {
                self.i += 1;
            }
            let s: &'a [u8] = self.s;
            let k = std::str::from_utf8(&s[from..self.i]).map_err(|e| e.to_string())?;
            self.i += 1;
            self.expect(b':')?;
            self.space();
            f(self, k)?;
            self.eat(b',');
        }
        Ok(())
    }
    fn array(&mut self, mut f: impl FnMut(&mut Self) -> Res<()>) -> Res<()> {
        self.expect(b'[')?;
        while !self.eat(b']') {
            f(self)?;
            self.eat(b',');
        }
        Ok(())
    }
    fn number(&mut self) -> Res<usize> {
        let from = self.i;
        while self.s.get(self.i).is_some_and(|c| c.is_ascii_digit()) {
            self.i += 1;
        }
        std::str::from_utf8(&self.s[from..self.i]).unwrap().parse().or_else(|_| self.bad())
    }
    fn truth(&mut self) -> Res<bool> {
        let t = self.s[self.i..].starts_with(b"true");
        self.skip()?;
        Ok(t)
    }
    fn skip(&mut self) -> Res<()> {
        self.space();
        match self.s.get(self.i) {
            Some(b'{') => self.object(|r, _| r.skip()),
            Some(b'[') => self.array(|r| r.skip()),
            Some(b'"') => self.skip_string(),
            Some(_) => {
                while self.s.get(self.i).is_some_and(|c| !matches!(c, b',' | b'}' | b']') && !c.is_ascii_whitespace()) {
                    self.i += 1;
                }
                Ok(())
            }
            None => self.bad(),
        }
    }

    /// Something from a macro has two places; the use of the macro counts.
    fn loc(&mut self) -> Res<Loc> {
        let mut l = Loc::default();
        let mut used = None;
        self.object(|r, k| {
            match k {
                "file" => r.file = r.string()?.into(),
                "line" => r.line = r.number()? as u32,
                "col" => l.col = r.number()? as u32,
                "offset" => l.offset = r.number()?,
                "tokLen" => l.len = r.number()?,
                "spellingLoc" => drop(r.loc()?),
                "expansionLoc" => used = Some(r.loc()?),
                _ => r.skip()?,
            }
            Ok(())
        })?;
        Ok(used.unwrap_or(Loc { file: self.file.clone(), line: self.line, ..l }))
    }

    fn node(&mut self) -> Res<Node> {
        let mut n = Node::default();
        self.object(|r, k| {
            match k {
                "id" => n.id = r.string()?,
                "kind" => n.kind = r.string()?,
                "name" => n.name = r.string()?,
                "value" if r.at(b'"') => n.value = Some(r.string()?),
                "storageClass" => n.storage = r.string()?,
                "tagUsed" => n.tag = r.string()?,
                "type" => {
                    r.object(|r, k| {
                        if k == "qualType" {
                            n.ty = r.string()?;
                            return Ok(());
                        }
                        r.skip()
                    })?;
                }
                "fixedUnderlyingType" => {
                    r.object(|r, k| {
                        if k == "qualType" {
                            n.fixed = r.string()?;
                            return Ok(());
                        }
                        r.skip()
                    })?;
                }
                "ownedTagDecl" => {
                    r.object(|r, k| {
                        if k == "id" {
                            n.owns = r.string()?;
                            return Ok(());
                        }
                        r.skip()
                    })?;
                }
                "completeDefinition" => n.complete = r.truth()?,
                "variadic" => n.variadic = r.truth()?,
                "inline" => n.inline = r.truth()?,
                "isBitfield" => n.bitfield = r.truth()?,
                "isImplicit" => n.implicit = r.truth()?,
                "isInvalid" => n.invalid = r.truth()?,
                "loc" => n.loc = r.loc()?,
                "range" => r.object(|r, k| {
                    let l = r.loc()?;
                    if k == "begin" {
                        n.begin = l;
                    } else {
                        n.end = l;
                    }
                    Ok(())
                })?,
                "inner" => r.array(|r| {
                    n.inner.push(r.node()?);
                    Ok(())
                })?,
                _ => r.skip()?,
            }
            Ok(())
        })?;
        Ok(n)
    }
}
