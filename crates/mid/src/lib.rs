//! Core: desugaring, optimisation, and checks between passes.
pub mod compact;
pub mod constants;
pub mod core;
pub mod desugar;
pub mod dump;
pub mod fusion;
pub mod hoist;
pub mod lambdas;
pub mod lift;
pub mod lint;
pub mod occur;
pub mod parts;
pub mod patterns;
pub mod prim;
pub mod simplify;
pub mod sink;
pub mod strict;
pub mod unpack;

use crate::core::Core;

/// Passes for programs and for parts of them.
pub(crate) const PASSES: [(&str, fn(&mut Core)); 7] = [
    ("simplify", |c| simplify::simplify(c, 3)),
    ("fusion", |c| {
        fusion::fuse(c);
    }),
    ("hoisting", hoist::hoist),
    ("sinking", sink::sink),
    ("strictness", strict::strictness),
    ("simplify again", |c| simplify::simplify(c, 2)),
    ("sinking again", |c| {
        sink::sink(c);
        simplify::simplify(c, 1)
    }),
];

/// What an `INLINE` pragma asks for, without the rest of what lambda sets are good for.
pub(crate) const PRAGMAS: (&str, fn(&mut Core)) = ("pragmas", |c| {
    if lambdas::lambdas(c, false) {
        simplify::simplify(c, 1)
    }
});

/// The optimisation pipeline. With `check`, Core is checked between passes and
/// the first problems found are returned. `release` adds what takes longer than
/// it saves in a program that is built often.
pub fn optimise(c: &mut Core, release: bool, check: bool) -> Vec<String> {
    let mut passes: Vec<(&str, fn(&mut Core))> = vec![("unpack", unpack::unpack)];
    passes.extend(PASSES);
    if !release {
        passes.push(PRAGMAS);
    } else {
        no_assertions(c);
        passes.push(("lambda sets", |c| {
            if lambdas::lambdas(c, true) {
                simplify::simplify(c, 2)
            }
        }));
        passes.push(("call patterns", |c| {
            if patterns::patterns(c) {
                simplify::simplify(c, 2)
            }
        }));
        // What has come apart since may take the fields of its arguments now.
        passes.push(("strictness again", strict::strictness));
        passes.push(("last simplify", |c| simplify::simplify(c, 2)));
    }
    passes.push(("constants", constants::constants));
    if release {
        passes.push(("lambda lifting", lift::lift));
    }
    for (name, f) in passes {
        compact::compact(c);
        f(c);
        if check {
            let errors = lint::lint(c);
            if !errors.is_empty() {
                return errors.into_iter().map(|e| format!("after {name}: {e}")).collect();
            }
        }
    }
    compact::compact(c);
    vec![]
}

/// `assert` only gives its second argument back, as in ghc's optimized builds.
fn no_assertions(c: &mut Core) {
    let Some(i) = c.assert.and_then(|v| c.tops.iter().position(|t| t.0 == v)) else { return };
    let core::CE::TyLam(a, b) = c.at(c.tops[i].1) else { return };
    let core::CE::Lam(vs, _) = c.at(b) else { return };
    let x = c.var(c.nth(vs, 1));
    let f = c.e(core::CE::Lam(vs, x));
    c.tops[i].1 = c.e(core::CE::TyLam(a, f));
}
