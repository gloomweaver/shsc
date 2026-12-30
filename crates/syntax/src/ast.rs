//! Flat surface AST. Nodes sit in arenas and refer to each other by index;
//! child lists are ranges of `Ast::extra`. Operator chains are kept unresolved
//! because fixities are only known after renaming.
use crate::intern::Sym;
use crate::lexer::Lit;
use crate::span::Span;

macro_rules! ids {
    ($($n:ident),*) => {$(
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
        pub struct $n(pub u32);
        impl From<u32> for $n { fn from(i: u32) -> $n { $n(i) } }
        impl From<$n> for u32 { fn from(i: $n) -> u32 { i.0 } }
    )*};
}
ids!(ExprId, PatId, TypeId, DeclId, StmtId, AltId, RhsId, FieldId, ConId, LitId);

/// Typed slice of `Ast::extra`.
pub struct List<T> {
    pub start: u32,
    pub len: u32,
    _t: std::marker::PhantomData<T>,
}
impl<T> Clone for List<T> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<T> Copy for List<T> {}
impl<T> std::fmt::Debug for List<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}+{}", self.start, self.len)
    }
}
impl<T> List<T> {
    pub fn new(start: u32, len: u32) -> List<T> {
        List { start, len, _t: std::marker::PhantomData }
    }
    pub fn empty() -> List<T> {
        List::new(0, 0)
    }
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }
}

/// Possibly qualified name; `q` is the empty symbol when unqualified.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Name {
    pub q: Sym,
    pub n: Sym,
}

impl Name {
    pub fn unqual(n: Sym) -> Name {
        Name { q: Sym(0), n }
    }
}

#[derive(Clone, Copy)]
pub enum Expr {
    Var(Name),
    Con(Name),
    Lit(LitId),
    App(ExprId, List<ExprId>),
    /// `e0 op1 e1 op2 e2`, with `NegMark` before a negated operand.
    Ops(List<ExprId>),
    NegMark,
    Lam(List<PatId>, ExprId),
    Let(List<DeclId>, ExprId),
    If(ExprId, ExprId, ExprId),
    MultiIf(RhsId),
    Case(ExprId, List<AltId>),
    LamCase(List<AltId>),
    /// `\\cases`: clauses without a name.
    LamCases(List<DeclId>),
    Do(List<StmtId>),
    Tuple(List<ExprId>),
    /// Tuple with holes, marked by `Wild` elements.
    TupleSection(List<ExprId>),
    /// `(# a, b #)`
    Unboxed(List<ExprId>),
    /// `(# | e | #)`: which alternative, counted from 0, and of how many.
    Sum(ExprId, u8, u8),
    List(List<ExprId>),
    /// from, then, to; the last two may be `NONE`.
    Seq(ExprId, ExprId, ExprId),
    ListComp(ExprId, List<StmtId>),
    /// `(e op)`; the operand may be an `Ops` chain.
    SectionL(ExprId, ExprId),
    /// `(op e)`: operator, operand.
    SectionR(ExprId, ExprId),
    RecCon(Name, List<FieldId>),
    RecUpd(ExprId, List<FieldId>),
    Sig(ExprId, TypeId),
    Paren(ExprId),
    /// `@ty` in argument position.
    TyArg(TypeId),
    // Only legal where the parser later turns the expression into a pattern.
    Wild,
    As(Sym, ExprId),
    Lazy(ExprId),
    Bang(ExprId),
    View(ExprId, ExprId),
    /// `[| .. |]`: one node, or a list of declarations.
    Quote(Quote, List<u32>),
    /// `'f` or, with the flag, `''T`.
    NameOf(Name, bool),
    /// `$e`, or `$$e` with the flag.
    Splice(ExprId, bool),
    /// `[q|text|]`
    Quasi(Name, LitId),
    /// Missing or broken code, only from `parse_recover`.
    Bad,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(u8)]
pub enum Quote {
    Exp,
    Typed,
    Pat,
    Type,
    Decls,
}

/// Missing optional child.
pub const NONE: u32 = u32::MAX;

#[derive(Clone, Copy)]
pub enum Pat {
    Wild,
    Var(Sym),
    Lit(LitId),
    NegLit(LitId),
    Con(Name, List<PatId>),
    /// `p0 op1 p1 ...`; operators are `Con` patterns without arguments.
    Ops(List<PatId>),
    /// Field patterns; the flag records a trailing `..`.
    Rec(Name, List<FieldId>, bool),
    Tuple(List<PatId>),
    Unboxed(List<PatId>),
    Sum(PatId, u8, u8),
    List(List<PatId>),
    As(Sym, PatId),
    Lazy(PatId),
    Bang(PatId),
    Sig(PatId, TypeId),
    View(ExprId, PatId),
    Paren(PatId),
    /// `@t` among the arguments of a constructor.
    TyArg(TypeId),
    /// `$e` or a quasi-quotation.
    Splice(ExprId),
}

#[derive(Clone, Copy)]
pub enum Type {
    Var(Sym),
    Con(Name),
    App(TypeId, List<TypeId>),
    Fun(TypeId, TypeId),
    List(TypeId),
    Tuple(List<TypeId>),
    /// `[]`, `(->)`, `(,)` with its arity.
    ListCon,
    FunCon,
    TupleCon(u32),
    /// Binders are `Var` or `Kinded` nodes.
    Forall(List<TypeId>, TypeId),
    Qual(List<TypeId>, TypeId),
    Kinded(TypeId, TypeId),
    /// Strict constructor field.
    Bang(TypeId),
    /// `a ~ b`
    Equal(TypeId, TypeId),
    Star,
    /// `t0 op1 t1 ...`; operators are `Con`, `Var` or `Promoted`.
    Ops(List<TypeId>),
    /// `'C`
    Promoted(Name),
    /// `'[a, b]`, also without the tick when it has several elements.
    PromotedList(List<TypeId>),
    PromotedTuple(List<TypeId>),
    /// `(# a, b #)`
    Unboxed(List<TypeId>),
    /// `(# a | b #)`
    Sum(List<TypeId>),
    /// Number, string or character.
    Lit(LitId),
    /// `$e` or a quasi-quotation.
    Splice(ExprId),
    Wild,
}

/// `field = value`, `field` alone (pun, value `NONE`) or `..` (empty name).
#[derive(Clone, Copy)]
pub struct Field {
    pub name: Name,
    /// `ExprId` or `PatId`, by context.
    pub val: u32,
}

#[derive(Clone, Copy)]
pub enum Stmt {
    Bind(PatId, ExprId),
    Let(List<DeclId>),
    Expr(ExprId),
}

#[derive(Clone, Copy)]
pub struct Alt {
    pub pat: PatId,
    pub rhs: RhsId,
}

/// Right-hand side. `guards` alternates statement-list start, length and body:
/// one triple for each `| g1, g2 = e`. An unguarded body has an empty list.
#[derive(Clone, Copy)]
pub struct Rhs {
    pub guards: List<u32>,
    pub wheres: List<DeclId>,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Assoc {
    Left,
    Right,
    None,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Strategy {
    None,
    Stock,
    Newtype,
    Anyclass,
    Via,
}

#[derive(Clone, Copy)]
pub struct Con {
    pub name: Sym,
    /// Field types, `Bang` where strict.
    pub args: List<TypeId>,
    /// Empty, or one label for each field.
    pub labels: List<Sym>,
    pub forall: List<TypeId>,
    pub ctx: List<TypeId>,
    /// GADT result type or `NONE`.
    pub result: u32,
    pub infix: bool,
}

#[derive(Clone, Copy)]
pub enum Decl {
    Sig(List<Sym>, TypeId),
    Fixity(Assoc, u32, List<Sym>),
    /// One equation of a function or variable; the renamer groups them.
    Clause(Sym, List<PatId>, RhsId),
    PatBind(PatId, RhsId),
    Data(u32),
    TypeSyn(Sym, List<TypeId>, TypeId),
    Class(u32),
    Instance(u32),
    /// Standalone `deriving instance ctx => head`.
    /// and the type after `via`, or `NONE`.
    Deriving(Strategy, TypeId, u32),
    Default(List<TypeId>),
    /// `foreign import`: Haskell name, entity literal or `NONE`, type.
    Foreign(Sym, u32, TypeId),
    /// `foreign export`: a function for C, its name there and its type.
    Export(Name, u32, TypeId),
    /// `type family` or `data family`, also inside a class.
    Family(u32),
    /// Equation of a type family: `type instance`, in an instance, of a closed
    /// family, or a default in a class.
    TyInst(TypeId, TypeId),
    /// `data instance` or `newtype instance`.
    DataInst(u32),
    /// `default f :: t` in a class.
    DefaultSig(List<Sym>, TypeId),
    PatSyn(u32),
    /// `$e`, a quasi-quotation or just an expression at the top level.
    Splice(ExprId),
    /// `pattern P :: t`
    PatSig(List<Sym>, TypeId),
}

#[derive(Clone, Copy)]
pub struct FamDecl {
    pub data: bool,
    pub name: Sym,
    pub vars: List<TypeId>,
    /// Parameters that only the result kind shows.
    pub more: u32,
    /// The kind of the result, or `NONE`.
    pub kind: TypeId,
    pub closed: bool,
    /// Parameters after the arrow of `= r | r -> a b`.
    pub inj: List<Sym>,
    /// Of a closed family.
    pub eqs: List<DeclId>,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum PatDir {
    /// `=`: also an expression, the same as the pattern.
    Both,
    /// `<-`: only a pattern.
    Match,
    /// `<- ... where`: the clauses build.
    Explicit,
}

#[derive(Clone, Copy)]
pub struct PatSyn {
    pub name: Sym,
    pub args: List<Sym>,
    /// The arguments are fields.
    pub record: bool,
    pub infix: bool,
    pub dir: PatDir,
    pub pat: PatId,
    /// The pattern as an expression, for `Both`.
    pub expr: ExprId,
    /// `PatBind`s of a constructor pattern.
    pub build: List<DeclId>,
}

#[derive(Clone, Copy)]
pub struct DataDecl {
    pub newtype: bool,
    pub ctx: List<TypeId>,
    /// Of the family, in a `data instance`.
    pub qual: Sym,
    /// The `type data` type that this is a constructor of.
    pub of: Option<Sym>,
    pub name: Sym,
    /// Any types in a `data instance`.
    pub vars: List<TypeId>,
    /// Parameters that only the kind signature shows.
    pub more: u32,
    /// That signature, or `NONE`.
    pub kind: TypeId,
    pub cons: List<ConId>,
    /// Triples of strategy number, class type and `via` type or `NONE`.
    pub deriv: List<u32>,
}

#[derive(Clone, Copy)]
pub struct ClassDecl {
    pub ctx: List<TypeId>,
    pub name: Sym,
    pub vars: List<TypeId>,
    /// Functional dependencies: (from count, to count, names...) flattened.
    pub deps: List<Sym>,
    pub decls: List<DeclId>,
}

#[derive(Clone, Copy)]
pub struct InstDecl {
    /// Full head with optional context.
    pub head: TypeId,
    pub decls: List<DeclId>,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Subs {
    None,
    All,
    Some(u32, u32),
    /// `T (.., P)`
    Both(u32, u32),
}

/// Import or export list entry. `Subs::Some` is a range of names in `extra`.
#[derive(Clone, Copy, Debug)]
pub struct Item {
    pub name: Name,
    pub module: bool,
    /// `pattern P`
    pub pattern: bool,
    /// `type T`
    pub typ: bool,
    pub subs: Subs,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct Import {
    /// A module, or a header with `c`.
    pub module: Sym,
    /// `import C "module"`. It is always qualified, or has a list or a full
    /// name as in `import C "module" as Module`.
    pub c: bool,
    /// The package of `import "package" M`, which may have a version: `"split@0.2.5"`.
    pub package: Option<Sym>,
    pub qualified: bool,
    pub alias: Option<Sym>,
    pub hiding: bool,
    pub items: Option<Vec<Item>>,
    pub span: Span,
}

/// Arena of nodes with their spans alongside.
pub struct Arena<T> {
    pub nodes: Vec<T>,
    pub spans: Vec<Span>,
}
impl<T> Default for Arena<T> {
    fn default() -> Self {
        Arena { nodes: Vec::new(), spans: Vec::new() }
    }
}

#[derive(Default)]
pub struct Ast {
    /// Empty when the file has no module header.
    pub name: Sym,
    pub exports: Option<Vec<Item>>,
    pub imports: Vec<Import>,
    pub decls: Vec<DeclId>,
    pub exts: Vec<Sym>,
    /// Names from INLINE pragmas, and where each pragma is.
    pub inline: Vec<(Sym, u32)>,
    /// Where the types with an UNPACK pragma start.
    pub unpack: Vec<u32>,
    /// The binders of `forall {a}`, sorted.
    pub braced: Vec<u32>,
    /// With RequiredTypeArguments: `(a -> b)` as a view pattern in parentheses, and as a type.
    pub view_types: Vec<(u32, u32)>,
    /// The kinds in `F @k a`, with the type that they are in.
    pub kind_args: Vec<(TypeId, TypeId)>,
    /// Names in the parts that `parse_recover` left out. That they are not in
    /// scope is no news.
    pub lost: Vec<Sym>,
    /// `do` blocks with a module in front, which has their functions.
    pub do_from: Vec<(ExprId, Sym)>,
    /// It has splices that were not run.
    pub unrun: bool,
    /// Some of them may define names or instances.
    pub loose: bool,

    pub expr: Arena<Expr>,
    pub pat: Arena<Pat>,
    pub ty: Arena<Type>,
    pub decl: Arena<Decl>,
    pub stmt: Arena<Stmt>,
    pub alt: Arena<Alt>,
    pub rhs: Arena<Rhs>,
    pub field: Arena<Field>,
    pub con: Arena<Con>,
    pub data: Vec<DataDecl>,
    pub class: Vec<ClassDecl>,
    pub inst: Vec<InstDecl>,
    pub family: Vec<FamDecl>,
    pub patsyn: Vec<PatSyn>,
    /// `type T :: kind`
    pub kind_sigs: Vec<(Sym, TypeId)>,
    /// The declarations in quotes, apart from those of the module. Their numbers
    /// start at `QUOTED`.
    pub quoted: Quoted,
    pub lits: Vec<Lit>,
    pub extra: Vec<u32>,
}

/// The type of the argument that `forall a ->` asks for: it stands for `a` and has one value.
pub const REQUIRED: &str = "(type)";

impl Ast {
    /// Whether an argument of this type came from `forall a ->`.
    pub fn is_required(&self, t: TypeId, names: &crate::intern::Interner) -> bool {
        matches!(self[t], Type::App(f, _) if matches!(self[f], Type::Con(n) if names.str(n.n) == REQUIRED))
    }
}

#[derive(Default)]
pub struct Quoted {
    pub data: Vec<DataDecl>,
    pub class: Vec<ClassDecl>,
    pub inst: Vec<InstDecl>,
    pub family: Vec<FamDecl>,
    pub patsyn: Vec<PatSyn>,
}
pub const QUOTED: u32 = 1 << 31;

/// A declaration by its number, in the module or in a quote.
pub fn pick<T: Copy>(own: &[T], quoted: &[T], i: u32) -> T {
    if i >= QUOTED { quoted[(i - QUOTED) as usize] } else { own[i as usize] }
}

macro_rules! arenas {
    ($($id:ident $node:ident $field:ident $span:ident;)*) => {
        $(impl std::ops::Index<$id> for Ast {
            type Output = $node;
            #[inline]
            fn index(&self, i: $id) -> &$node { &self.$field.nodes[i.0 as usize] }
        }
        impl Ast {
            #[inline]
            pub fn $span(&self, i: $id) -> Span { self.$field.spans[i.0 as usize] }
        })*
        impl Ast {
            /// Moves every node to another position.
            pub fn relocate(&mut self, f: impl Fn(Span) -> Span) {
                $(self.$field.spans.iter_mut().for_each(|s| *s = f(*s));)*
                // Pragmas are not for text from splices.
                self.unpack.clear();
                self.inline.clear();
            }
        }
    };
}
arenas! {
    ExprId Expr expr expr_span;
    PatId Pat pat pat_span;
    TypeId Type ty type_span;
    DeclId Decl decl decl_span;
    StmtId Stmt stmt stmt_span;
    AltId Alt alt alt_span;
    RhsId Rhs rhs rhs_span;
    FieldId Field field field_span;
    ConId Con con con_span;
}

impl From<u32> for Sym {
    fn from(i: u32) -> Sym {
        Sym(i)
    }
}

impl Ast {
    /// The variables that a pattern binds, without those of `..`.
    pub fn pat_vars(&self, p: PatId, out: &mut Vec<Sym>) {
        match self[p] {
            Pat::Var(s) => out.push(s),
            Pat::As(s, p) => {
                out.push(s);
                self.pat_vars(p, out);
            }
            Pat::Con(_, l) | Pat::Ops(l) | Pat::Tuple(l) | Pat::Unboxed(l) | Pat::List(l) => self.list(l).for_each(|p| self.pat_vars(p, out)),
            Pat::Rec(_, fs, _) => {
                for f in self.list(fs) {
                    let f = self[f];
                    if f.val == NONE {
                        out.push(f.name.n);
                    } else {
                        self.pat_vars(PatId(f.val), out);
                    }
                }
            }
            Pat::Sum(p, ..) | Pat::Lazy(p) | Pat::Bang(p) | Pat::Sig(p, _) | Pat::View(_, p) | Pat::Paren(p) => self.pat_vars(p, out),
            Pat::Wild | Pat::Lit(_) | Pat::NegLit(_) | Pat::TyArg(_) | Pat::Splice(_) => {}
        }
    }
    #[inline]
    pub fn raw<T>(&self, l: List<T>) -> &[u32] {
        &self.extra[l.start as usize..(l.start + l.len) as usize]
    }
    #[inline]
    pub fn list<T: From<u32>>(&self, l: List<T>) -> impl DoubleEndedIterator<Item = T> + ExactSizeIterator + '_ {
        self.raw(l).iter().map(|i| T::from(*i))
    }
    /// `(guard statements, body)` for each alternative of a right-hand side.
    pub fn guards(&self, r: Rhs) -> impl Iterator<Item = (List<StmtId>, ExprId)> + '_ {
        self.raw(r.guards).chunks(3).map(|c| (List::new(c[0], c[1]), ExprId(c[2])))
    }
    pub fn node_count(&self) -> usize {
        self.expr.nodes.len() + self.pat.nodes.len() + self.ty.nodes.len() + self.decl.nodes.len()
    }
}

crate::save_plain!(
    ExprId, PatId, TypeId, DeclId, StmtId, AltId, RhsId, FieldId, ConId, LitId, Name, Expr, Pat, Type, Decl, Stmt, Alt, Rhs, Field,
    Con, DataDecl, ClassDecl, InstDecl, FamDecl, PatSyn, Item, Assoc,
);
crate::save_struct! {
    Import { module, c, package, qualified, alias, hiding, items, span }
    Quoted { data, class, inst, family, patsyn }
    Ast {
        name, exports, imports, decls, exts, inline, unpack, braced, view_types, kind_args, lost, do_from, unrun, loose, expr, pat, ty, decl, stmt, alt, rhs, field, con, data, class, inst, family, patsyn,
        kind_sigs, quoted, lits, extra,
    }
}
impl<T: crate::save::Save> crate::save::Save for Arena<T> {
    fn put(&self, o: &mut crate::save::Out) {
        self.nodes.put(o);
        self.spans.put(o);
    }
    fn get(i: &mut crate::save::In) -> Self {
        Arena { nodes: Vec::get(i), spans: Vec::get(i) }
    }
}
