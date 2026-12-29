//! Core: desugaring, optimisation, and checks between passes.
pub mod constants;
pub mod core;
pub mod desugar;
pub mod dump;

pub mod prim;
pub mod lint;
pub mod occur;
pub mod simplify;
pub mod strict;

use crate::core::Core;

/// The optimisation pipeline. With `check`, Core is checked between passes and
/// the first problems found are returned.
pub fn optimise(c: &mut Core, check: bool) -> Vec<String> {
    let passes: [(&str, fn(&mut Core)); 4] = [
        ("simplify", |c| simplify::simplify(c, 3)),
        ("strictness", strict::strictness),
        ("simplify again", |c| simplify::simplify(c, 3)),
        ("constants", constants::constants),
    ];
    for (name, f) in passes {
        f(c);
        if check {
            let errors = lint::lint(c);
            if !errors.is_empty() {
                return errors.into_iter().map(|e| format!("after {name}: {e}")).collect();
            }
        }
    }
    vec![]
}
