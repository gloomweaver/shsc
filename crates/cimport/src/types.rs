//! C types, read from the text that clang prints for them.

#[derive(Clone, Debug, PartialEq)]
pub enum Type {
    Void,
    Bool,
    /// Haskell's name for a number type.
    Num(&'static str),
    Named(String),
    /// `struct`, `union` or `enum`, and the name.
    Tag(&'static str, String),
    /// What it points to, and whether that is `const`.
    Ptr(Box<Type>, bool),
    Array(Box<Type>, Option<u64>),
    Fun(Box<Type>, Vec<Type>, bool),
    /// Something without an equivalent in Haskell.
    Other(String),
}

pub fn parse(s: &str) -> Type {
    let other = || Type::Other(s.to_string());
    if s.contains("(unnamed") || s.contains("(anonymous") {
        return other();
    }
    let toks = tokens(s);
    let mut p = P { t: &toks, i: 0 };
    let t = p.whole();
    match t {
        Some(t) if p.i == toks.len() => t.0,
        _ => other(),
    }
}

fn tokens(s: &str) -> Vec<&str> {
    let mut out = Vec::new();
    let mut i = 0;
    while let Some(c) = s[i..].chars().next() {
        let word = |c: char| c.is_alphanumeric() || c == '_' || c == '$';
        let n = match c {
            c if word(c) => s[i..].find(|c| !word(c)).unwrap_or(s.len() - i),
            _ if s[i..].starts_with("...") => 3,
            c => c.len_utf8(),
        };
        if !c.is_whitespace() {
            out.push(&s[i..i + n]);
        }
        i += n;
    }
    out
}

struct P<'a> {
    t: &'a [&'a str],
    i: usize,
}

impl P<'_> {
    fn at(&self, s: &str) -> bool {
        self.t.get(self.i) == Some(&s)
    }
    fn eat(&mut self, s: &str) -> bool {
        let y = self.at(s);
        self.i += y as usize;
        y
    }
    /// Skips words that do not matter; was `const` among them?
    fn qualifiers(&mut self) -> bool {
        let mut c = false;
        while let Some(w) = self.t.get(self.i) {
            match *w {
                "const" => c = true,
                "volatile" | "restrict" | "__restrict" | "__restrict__" | "_Nonnull" | "_Nullable" | "_Null_unspecified" | "__const" | "__volatile__" | "__extension__" => {}
                "__attribute__" => {
                    let mut depth = 0;
                    self.i += 1;
                    while let Some(w) = self.t.get(self.i) {
                        depth += (*w == "(") as i32 - (*w == ")") as i32;
                        if depth == 0 {
                            break;
                        }
                        self.i += 1;
                    }
                }
                _ => break,
            }
            self.i += 1;
        }
        c
    }

    fn whole(&mut self) -> Option<(Type, bool)> {
        let mut konst = self.qualifiers();
        let mut words: Vec<&str> = Vec::new();
        let mut t = None;
        while let Some(w) = self.t.get(self.i).copied() {
            match w {
                "struct" | "union" | "enum" if t.is_none() && words.is_empty() => {
                    self.i += 1;
                    let n = self.t.get(self.i)?.to_string();
                    t = Some(Type::Tag(if w == "struct" { "struct" } else if w == "union" { "union" } else { "enum" }, n));
                }
                "unsigned" | "signed" | "int" | "char" | "short" | "long" | "float" | "double" | "void" | "_Bool" | "bool" | "_Complex" | "__int128" => words.push(w),
                // What clang 21 and later call the type of `sizeof` and the like. No header declares them.
                "__size_t" if t.is_none() && words.is_empty() => t = Some(Type::Num("Word")),
                "__ptrdiff_t" | "__signed_size_t" if t.is_none() && words.is_empty() => t = Some(Type::Num("Int")),
                w if t.is_none() && words.is_empty() && w.starts_with(|c: char| c.is_alphabetic() || c == '_') => t = Some(Type::Named(w.to_string())),
                _ => break,
            }
            self.i += 1;
            konst |= self.qualifiers();
        }
        let t = match t {
            Some(t) => t,
            None => {
                let n = |w: &str| words.iter().filter(|x| **x == w).count();
                let un = n("unsigned") > 0;
                let pick = |s, u| Type::Num(if un { u } else { s });
                match 0 {
                    _ if words.is_empty() || n("_Complex") + n("__int128") > 0 => return None,
                    _ if n("void") > 0 => Type::Void,
                    _ if n("_Bool") + n("bool") > 0 => Type::Bool,
                    _ if n("float") > 0 => Type::Num("Float"),
                    _ if n("double") > 0 && n("long") > 0 => return None,
                    _ if n("double") > 0 => Type::Num("Double"),
                    _ if n("char") > 0 && n("signed") > 0 => Type::Num("CSChar"),
                    _ if n("char") > 0 => pick("CChar", "CUChar"),
                    _ if n("short") > 0 => pick("CShort", "CUShort"),
                    _ if n("long") > 0 => pick("Int", "Word"),
                    _ => pick("CInt", "CUInt"),
                }
            }
        };
        self.declarator(t, konst)
    }

    fn declarator(&mut self, mut t: Type, mut konst: bool) -> Option<(Type, bool)> {
        while self.eat("*") {
            t = Type::Ptr(Box::new(t), konst);
            konst = self.qualifiers();
        }
        if self.at("^") {
            return None;
        }
        // `(*...)` groups; other parentheses hold parameters.
        if self.at("(") && self.t.get(self.i + 1).is_some_and(|w| matches!(*w, "*" | "^" | "(")) {
            let from = self.i + 1;
            let mut depth = 0;
            loop {
                match *self.t.get(self.i)? {
                    "(" => depth += 1,
                    ")" => depth -= 1,
                    _ => {}
                }
                self.i += 1;
                if depth == 0 {
                    break;
                }
            }
            let close = self.i - 1;
            let t = self.suffix(t)?;
            let after = std::mem::replace(&mut self.i, from);
            let r = self.declarator(t, konst)?;
            if self.i != close {
                return None;
            }
            self.i = after;
            return Some(r);
        }
        Some((self.suffix(t)?, konst))
    }

    fn suffix(&mut self, t: Type) -> Option<Type> {
        if self.eat("[") {
            let n = match self.t.get(self.i)?.parse() {
                Ok(n) => {
                    self.i += 1;
                    Some(n)
                }
                Err(_) => None,
            };
            if !self.eat("]") {
                return None;
            }
            let t = self.suffix(t)?;
            return Some(Type::Array(Box::new(t), n));
        }
        if self.eat("(") {
            let (mut args, mut more) = (Vec::new(), false);
            while !self.eat(")") {
                if self.eat("...") {
                    more = true;
                } else {
                    args.push(self.whole()?.0);
                }
                self.eat(",");
            }
            self.qualifiers();
            if args == [Type::Void] {
                args.clear();
            }
            return Some(Type::Fun(Box::new(t), args, more));
        }
        Some(t)
    }
}

/// What a parameter of an array or function type really is.
pub fn decay(t: Type) -> Type {
    match t {
        Type::Array(t, _) => Type::Ptr(t, false),
        t @ Type::Fun(..) => Type::Ptr(Box::new(t), false),
        t => t,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use Type::*;
    #[test]
    fn read() {
        let ptr = |t, c| Ptr(Box::new(t), c);
        assert_eq!(parse("const char *"), ptr(Num("CChar"), true));
        assert_eq!(parse("const unsigned char *const *"), ptr(ptr(Num("CUChar"), true), true));
        assert_eq!(parse("int[2][3]"), Array(Box::new(Array(Box::new(Num("CInt")), Some(3))), Some(2)));
        assert_eq!(parse("void (*)(void *, unsigned int)"), ptr(Fun(Box::new(Void), vec![ptr(Void, false), Num("CUInt")], false), false));
        assert_eq!(parse("int (const char *, ...)"), Fun(Box::new(Num("CInt")), vec![ptr(Num("CChar"), true)], true));
        // A function that returns a function pointer.
        let sig = ptr(Fun(Box::new(Void), vec![Num("CInt")], false), false);
        assert_eq!(parse("void (*(int, void (*)(int)))(int)"), Fun(Box::new(sig.clone()), vec![Num("CInt"), sig], false));
        assert_eq!(parse("struct stat *restrict"), ptr(Tag("struct", "stat".into()), false));
        assert!(matches!(parse("long double"), Other(_)));
        assert!(matches!(parse("struct (unnamed struct at a.h:1:2)"), Other(_)));
        assert_eq!(parse("unsigned long long"), Num("Word"));
        assert_eq!(parse("__size_t (const char *)"), Fun(Box::new(Num("Word")), vec![ptr(Num("CChar"), true)], false));
    }
}
