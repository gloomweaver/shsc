//! Operator chains, grouped by precedence so that each level can be laid out by itself.
use super::tree::N;
use crate::span::Span;
use std::collections::HashMap;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Dir {
    L,
    R,
    N,
}
pub type Fix = (Dir, u32);

/// The operators of the base library whose fixity is not `infixl 9`, and the modules
/// that export them. Like Ormolu, this goes by what a file imports. Fixities that the
/// file itself declares are not looked at, so that the layout of an expression does not
/// depend on another place.
const KNOWN: &[(&str, Dir, u32, &str)] = &[
    ("Prelude", Dir::R, 0, "$ $! seq"),
    ("Prelude", Dir::L, 1, ">> >>="),
    ("Prelude", Dir::R, 1, "=<<"),
    ("Prelude", Dir::R, 2, "||"),
    ("Prelude", Dir::R, 3, "&&"),
    ("Prelude", Dir::N, 4, "== /= < <= > >= elem notElem ~"),
    ("Prelude", Dir::L, 4, "<$> <$ <* *> <*>"),
    ("Prelude", Dir::R, 5, ": ++"),
    ("Prelude", Dir::R, 6, "<>"),
    ("Prelude", Dir::L, 6, "+ -"),
    ("Prelude", Dir::L, 7, "* / quot rem div mod"),
    ("Prelude", Dir::R, 8, "^ ^^ **"),
    ("Prelude", Dir::R, 9, "."),
    ("Data.Function", Dir::L, 0, "on"),
    ("Data.Function", Dir::L, 1, "&"),
    ("Data.Functor", Dir::L, 1, "<&>"),
    ("Data.Functor", Dir::L, 4, "$>"),
    ("Control.Monad", Dir::R, 1, ">=> <=<"),
    ("Control.Monad", Dir::L, 4, "<$!>"),
    ("Control.Applicative", Dir::L, 3, "<|>"),
    ("Control.Applicative", Dir::L, 4, "<**>"),
    ("Control.Arrow Control.Category", Dir::R, 1, ">>> <<<"),
    ("Control.Arrow", Dir::R, 1, "^>> >>^ <<^ ^<<"),
    ("Control.Arrow", Dir::R, 2, "||| +++"),
    ("Control.Arrow", Dir::R, 3, "*** &&&"),
    ("Data.List", Dir::N, 5, "\\\\"),
    ("Data.List.NonEmpty", Dir::R, 5, ":| <|"),
    ("Data.Complex", Dir::N, 6, ":+"),
    ("Data.Ratio", Dir::L, 7, "%"),
    ("Data.Bits", Dir::L, 5, ".|."),
    ("Data.Bits", Dir::L, 6, "xor .^."),
    ("Data.Bits", Dir::L, 7, ".&."),
    ("Data.Bits", Dir::L, 8, "shift shiftL shiftR rotate rotateL rotateR .<<. .>>. !<<. !>>."),
    ("System.FilePath System.FilePath.Posix", Dir::R, 5, "</>"),
    ("System.FilePath System.FilePath.Posix", Dir::R, 7, "<.>"),
    ("Data.Sequence", Dir::R, 5, "<| :<| ><"),
    ("Data.Sequence", Dir::L, 5, "|> :|>"),
    ("Text.Parsec Text.ParserCombinators.Parsec Text.Megaparsec", Dir::N, 0, "<?>"),
    ("Text.Parsec Text.ParserCombinators.Parsec", Dir::R, 1, "<|>"),
    ("Data.Aeson", Dir::R, 8, ".="),
    ("Test.QuickCheck", Dir::R, 0, "==>"),
    ("Test.QuickCheck", Dir::R, 1, ".&&. .||."),
    ("Test.QuickCheck", Dir::N, 4, "=== =/="),
    ("Test.HUnit Test.Tasty.HUnit", Dir::N, 1, "@?= @=? @?"),
    ("Control.Lens Lens.Micro Optics", Dir::R, 4, ".~ %~ ?~ +~ -~ *~ <>~"),
    ("Control.Lens Lens.Micro Optics", Dir::L, 8, "^. ^.. ^?"),
    ("Control.Lens Lens.Micro", Dir::L, 1, "&"),
    ("Optics", Dir::L, 1, "&"),
    ("Optics", Dir::L, 9, "%"),
];

/// `prelude` says whether it is imported without a line that says so.
pub fn known(imports: &[String], prelude: bool) -> HashMap<String, Fix> {
    let mut m = HashMap::new();
    for (from, d, p, l) in KNOWN {
        if *from == "Prelude" && (prelude || imports.iter().any(|i| i.starts_with("GHC."))) || from.split(' ').any(|f| imports.iter().any(|i| i == f)) {
            m.extend(l.split_whitespace().map(|o| (o.to_string(), (*d, *p))));
        }
    }
    m
}

pub enum Op<'t> {
    Leaf(&'t N),
    /// Operands, and the operators between them.
    Chain(Vec<Op<'t>>, Vec<(&'t N, Fix)>),
}

impl<'t> Op<'t> {
    /// Splits at the operators that bind least.
    pub fn build(mut l: Vec<&'t N>, mut ops: Vec<(&'t N, Fix)>) -> Op<'t> {
        if ops.is_empty() {
            return Op::Leaf(l[0]);
        }
        let min = ops.iter().map(|o| o.1 .1).min().unwrap();
        let (mut parts, mut seps) = (Vec::new(), Vec::new());
        while let Some(i) = ops.iter().position(|o| o.1 .1 == min) {
            let (rest, rest_ops) = (l.split_off(i + 1), ops.split_off(i + 1));
            seps.push(ops.pop().unwrap());
            parts.push(Op::build(l, ops));
            (l, ops) = (rest, rest_ops);
        }
        parts.push(Op::build(l, ops));
        Op::Chain(parts, seps)
    }
    pub fn span(&self) -> Span {
        match self {
            Op::Leaf(n) => n.sp,
            Op::Chain(l, _) => Span::new(l[0].span().lo, l[l.len() - 1].span().hi),
        }
    }
    pub fn last(&self) -> &'t N {
        match self {
            Op::Leaf(n) => n,
            Op::Chain(l, _) => l[l.len() - 1].last(),
        }
    }
}
