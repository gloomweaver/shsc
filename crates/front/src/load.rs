//! Finds, reads and parses the modules a program needs, in dependency order.
use crate::{derive, source};
use std::path::{Path, PathBuf};
use syntax::ast::Ast;
use syntax::intern::{FxMap, Interner, Sym};
use syntax::lexer::{self, Reserved};
use syntax::parser;

pub struct Source {
    pub name: Sym,
    pub file: String,
    pub src: String,
    /// The module itself, then the instances generated for its `deriving`s.
    pub ast: Ast,
    pub derived: Option<Ast>,
    /// Indices of imported modules, one for each entry of `ast.imports`.
    pub deps: Vec<usize>,
    pub implicit_prelude: bool,
    /// For text from the interactive prompt.
    pub repl: Option<Context>,
}

/// What the interactive prompt sees besides its imports.
#[derive(Clone, Default, Debug)]
pub struct Context {
    /// Earlier inputs, the latest first; each hides what comes after it.
    pub session: Vec<usize>,
    /// Modules whose whole top-level scope is visible.
    pub inside: Vec<usize>,
    /// Whether the module can use its own names. If not, only `generated`
    /// ones, so that `x <- f x` means the earlier `x`.
    pub recursive: bool,
    pub generated: Vec<Sym>,
}

pub struct Loader<'a> {
    pub names: &'a mut Interner,
    reserved: Reserved,
    /// Searched in order. The last one is the bundled library.
    dirs: Vec<PathBuf>,
    pub mods: Vec<Source>,
    state: FxMap<Sym, Option<usize>>,
    base: Sym,
    prelude: Sym,
    main: Sym,
}

pub const BASE: &str = "Shsc.Base";

impl<'a> Loader<'a> {
    pub fn new(names: &'a mut Interner, dirs: Vec<PathBuf>) -> Loader<'a> {
        let reserved = Reserved::new(names);
        let (base, prelude, main) =
            (names.intern(BASE), names.intern("Prelude"), names.intern("Main"));
        Loader {
            names,
            reserved,
            dirs,
            mods: Vec::new(),
            state: FxMap::default(),
            base,
            prelude,
            main,
        }
    }

    /// Goes on from modules that were loaded before.
    pub fn resume(names: &'a mut Interner, dirs: Vec<PathBuf>, mods: Vec<Source>) -> Loader<'a> {
        let mut l = Loader::new(names, dirs);
        l.state = mods.iter().enumerate().map(|(i, m)| (m.name, Some(i))).collect();
        l.mods = mods;
        l
    }

    /// Loads `file` and everything it imports. `Shsc.Base` always comes first.
    pub fn program(&mut self, file: &Path) -> Result<(), String> {
        self.module(self.base, "<command line>")?;
        self.file(file, None)?;
        Ok(())
    }

    pub fn module(&mut self, name: Sym, from: &str) -> Result<usize, String> {
        match self.state.get(&name) {
            Some(Some(i)) => return Ok(*i),
            Some(None) => {
                return Err(format!("{from}: error: module imports form a cycle through `{}'", self.names.str(name)))
            }
            None => {}
        }
        let rel = self.names.str(name).replace('.', "/");
        for d in &self.dirs {
            for ext in [".hs", ".lhs"] {
                let p = d.join(format!("{rel}{ext}"));
                if p.is_file() {
                    return self.file(&p, Some(name));
                }
            }
        }
        Err(format!("{from}: error: could not find module `{}'", self.names.str(name)))
    }

    pub fn file(&mut self, path: &Path, want: Option<Sym>) -> Result<usize, String> {
        let file = path.display().to_string();
        let bytes = std::fs::read(path).map_err(|e| format!("{file}: error: {e}"))?;
        let mut src = String::from_utf8(bytes).map_err(|_| format!("{file}: error: the file is not UTF-8"))?;
        if path.extension().is_some_and(|e| e == "lhs") {
            src = source::unlit(&src);
        }
        if source::wants_cpp(&src) {
            let dir = path.parent().unwrap_or(Path::new("")).to_path_buf();
            src = source::Cpp::new(dir).run(&src).map_err(|(l, e)| format!("{file}:{l}:1: error: {e}"))?;
        }
        self.text(file, src, want, None)
    }

    /// Adds a module from its text.
    pub fn text(&mut self, file: String, src: String, want: Option<Sym>, repl: Option<Context>) -> Result<usize, String> {
        let mut lexed = lexer::lex(&src, self.names, &self.reserved);
        if let Some(e) = lexed.errors.first() {
            return Err(e.render(&file, &src));
        }
        let mut ast = parser::parse(&mut lexed, self.names).map_err(|e| e.render(&file, &src))?;
        if ast.name == Sym(0) {
            ast.name = self.main;
        }
        let name = ast.name;
        if want.is_some_and(|w| w != name) {
            return Err(format!("{file}:1:1: error: file defines module `{}'", self.names.str(name)));
        }
        self.state.insert(name, None);
        let no_prelude = ast.exts.iter().any(|e| self.names.str(*e) == "NoImplicitPrelude");
        let implicit_prelude = !no_prelude && !ast.imports.iter().any(|i| i.module == self.prelude);
        let mut deps = Vec::with_capacity(ast.imports.len() + 1);
        for i in &ast.imports {
            let (l, c) = syntax::span::line_col(&src, i.span.lo);
            deps.push(self.module(i.module, &format!("{file}:{l}:{c}"))?);
        }
        if implicit_prelude {
            deps.push(self.module(self.prelude, &file)?);
        }
        let derived = match derive::instances(&ast, self.names) {
            Err(e) => return Err(e.render(&file, &src)),
            Ok(text) if text.is_empty() => None,
            Ok(text) => {
                let mut lexed = lexer::lex(&text, self.names, &self.reserved);
                let a = parser::parse(&mut lexed, self.names)
                    .map_err(|e| format!("internal error in derived code: {}", e.render(&file, &text)))?;
                Some(a)
            }
        };
        let i = self.mods.len();
        self.mods.push(Source { name, file, src, ast, derived, deps, implicit_prelude, repl });
        self.state.insert(name, Some(i));
        Ok(i)
    }
}
