//! What a file of settings says, whether it is TOML or YAML: tables, lists and words,
//! with the lines they are on.

#[derive(Clone, Debug, PartialEq)]
pub enum Val {
    /// In YAML, nothing behind the colon.
    Empty,
    Word(String),
    Bool(bool),
    /// A number or date of TOML, as it is written.
    Other(String),
    List(Vec<Node>),
    Map(Vec<(Node, Node)>),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Node {
    pub v: Val,
    /// 1-based.
    pub line: usize,
    /// In YAML, the byte where it ends.
    pub(crate) hi: usize,
}

pub type Res<T> = Result<T, String>;

/// An error at a line of the file, to put behind its name.
pub fn at<T>(line: usize, e: impl std::fmt::Display) -> Res<T> {
    Err(format!("{line}: {e}"))
}

impl Node {
    pub fn size(&self) -> usize {
        1 + match &self.v {
            Val::List(l) => l.iter().map(Node::size).sum(),
            Val::Map(l) => l.iter().map(|x| 1 + x.1.size()).sum(),
            _ => 0,
        }
    }
    pub fn word(&self) -> Res<&str> {
        match &self.v {
            Val::Word(s) => Ok(s),
            Val::Empty => at(self.line, "a value is missing"),
            Val::Bool(b) => at(self.line, format!("write quotes around it: \"{b}\"")),
            Val::Other(s) => at(self.line, format!("write quotes around it: \"{s}\"")),
            Val::List(_) => at(self.line, "one value is expected here, not a list"),
            Val::Map(_) => at(self.line, "one value is expected here, not a table"),
        }
    }
    /// A word, or a number or date without quotes.
    pub fn text(&self) -> Res<&str> {
        match &self.v {
            Val::Other(s) => Ok(s),
            _ => self.word(),
        }
    }
    pub fn yes(&self) -> Res<bool> {
        match &self.v {
            Val::Bool(b) => Ok(*b),
            _ => match self.text()? {
                "true" => Ok(true),
                "false" => Ok(false),
                w => at(self.line, format!("write `true' or `false', not `{w}'")),
            },
        }
    }
    pub fn map(&self) -> Res<&[(Node, Node)]> {
        match &self.v {
            Val::Map(l) => Ok(l),
            Val::Empty => Ok(&[]),
            _ => at(self.line, "a table of names and values is expected here"),
        }
    }
    pub fn list(&self) -> Res<&[Node]> {
        match &self.v {
            Val::List(l) => Ok(l),
            Val::Empty => Ok(&[]),
            _ => at(self.line, "a list is expected here, such as [\"a\", \"b\"]"),
        }
    }
    /// A list of words; one word alone will do.
    pub fn words(&self) -> Res<Vec<&str>> {
        match &self.v {
            Val::List(_) | Val::Empty => self.list()?.iter().map(Node::word).collect(),
            Val::Map(_) => self.list().map(|_| vec![]),
            _ => Ok(vec![self.word()?]),
        }
    }
    pub fn get(&self, key: &str) -> Option<&Node> {
        let Val::Map(l) = &self.v else { return None };
        l.iter().find(|x| x.0.word() == Ok(key)).map(|x| &x.1)
    }
    /// The entries of a table that may only have these keys.
    pub fn only(&self, keys: &[&str]) -> Res<&[(Node, Node)]> {
        let l = self.map()?;
        match l.iter().find(|x| !keys.contains(&x.0.word().unwrap())) {
            Some((k, _)) => at(k.line, format!("unknown key `{}'; there are {}", k.word()?, keys.join(", "))),
            None => Ok(l),
        }
    }
}
