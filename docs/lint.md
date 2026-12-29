# shsc lint

```bash
shsc lint [PATH]...        # every .hs file below the current folder, or those named
shsc lint --fix [PATH]...  # also changes what can be changed safely
```

It prints `file:line:column: warning: ... [rule]` and fails when it finds anything, so
it can stand in CI. There is nothing to configure. The same advice shows up in editors.

| Rule | Finds | `--fix` |
| --- | --- | --- |
| `unused-import` | imports, and names in import lists, that nothing uses | removes them |
| `unused-definition` | local definitions nobody uses; top-level ones and types that are neither exported nor used by anything that is | |
| `shadowing` | a variable that hides another one of the same module | |
| `missing-pattern` | functions and cases that some value falls through, with an example | |
| `unreachable` | equations and alternatives that can never be chosen | |
| `pure-effect` | `pureC` around a call that returns `()` | |
| `simplify` | `if c then True else False`, comparing with `True`, doubled parentheses, `length xs == 0`, `concat (map f xs)`, `x <- a; return x` | the first and the third |

`pureC` turns the result of a C function into a plain value. That is right for
functions without side effects, such as `M.hypot`. A function that returns `()` can
only be called for its side effect, which would then happen late, twice or never:

```haskell
import C "raylib.h" as RL

broken = pureC (RL.clearBackground RL.RAYWHITE)  -- warning: run it in IO
```

`pure-effect` sees calls and compositions (`pureC (f x)`, `pureC $ f x`, `pureC . f`)
of functions with a type signature, from headers or written by hand. It cannot know
whether a function that does return something also has side effects.

A rule that cannot be sure says nothing:

- An import that brings instances which no other import brings becomes
  `import M ()`, which counts as used.
- Names that start with `_` are never reported.
- Unused arguments and unused parts of a pattern are not reported.
- A constructor with a type or a context of its own (GADTs) counts as impossible when it is missing.
- Files with CPP are not checked for unused names, since other settings may use them,
  and not at all when an `#include` puts text into them.
- Names are the compiler's, so your own `length` is not mistaken for the library's.

A file with errors is not checked; the errors are shown.
