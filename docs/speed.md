# Closing the gap to `ghc -O1`

What was tried in December 2026 to make compiled programs faster, what it brought and what
was not kept. nofib's programs, side by side in one run of `tools/speed.py`, 70 programs
over 10 ms, geometric mean of the run time relative to `ghc -O1` (GHC 9.10.3):

| | version 0.3.0 | four ideas and more | the slowest programs |
| --- | --- | --- | --- |
| `shsc build` | 1.81 | 1.38 | 1.29 |
| `shsc build -O` | 1.54 | 1.15 | 1.04 |

With `-O`, 30 of the 70 are faster than with ghc and two take more than twice as long:
dom-lt 2.6 and cryptarithm2 2.2.

The VM was never idle. CPU time, best of 3 to 5 interleaved runs: a few percent for one
program mean nothing.

## Four ideas from papers

| | nofib, run time | compile time | size | kept |
| --- | --- | --- | --- | --- |
| Call-pattern specialisation | 0.991, later another 0.993 | +1.5 %, later another +1.5 % | +1.3 % | with `-O` |
| The same in normal builds | 1.005 | +2.8 % | | no |
| Lambda set specialisation | 0.989 | +3.3 % | +1.4 % | with `-O` |
| Loops over lists merged | 0.942 | +3.4 % | +1 % | always |
| Pointer tagging | 1.047 | | | no |

**Call patterns** (Peyton Jones, 2007; `patterns.rs`). A loop that takes a value apart and
calls itself with one it has just built gets a copy that takes the fields. The versions of
a loop often call each other: a zip alternates between "has one element" and "has none".
Such loops are put inside of each other if there is one way in. That took a program with
the vector package from 0.19 to 0.11 s.

**Lambda sets** (Brandon and others, 2023; `lambdas.rs`). A function whose parameter is a
known function gets a copy that calls it directly and takes what it captures. Only sets of
one function are done. The mean hides that two programs became 17 % faster.

**Merging loops** (`fusion.rs`). A loop over a list that another loop makes needs no list.
This works on the loops themselves and not on names of library functions.

**Pointer tagging** (Marlow and others, 2007) was done in full for `-O` on the branch
`tags`. All output was right, and programs were 5 % slower: exp3_8 by 63 %, knights by 40 %.
Probably because tags have to be taken off at every access, while without them one load tells
the constructor, from memory that is needed soon anyway; this was not measured by itself.

## What else made the difference

- Overloaded functions that call themselves are specialised (1.52 to 1.36 with `-O`).
- `INLINE` and `UNPACK` pragmas count, strict number fields are stored in the constructor,
  join points do not build what is taken apart at once: 7 %.
- Bindings move into the only branch that uses them (`sink.rs`), parameters after a type
  binder count as parameters: 3 %.
- Long loops in `ST` and `IO` are compiled as loops. A limit on the depth of a search had
  left them out. A program that searches text went from 0.73 to 0.11 s, as with ghc.

Programs with packages, CPU time in seconds:

| | before | now | ghc | ghc without rules |
| --- | --- | --- | --- | --- |
| vector | 1.6 | 0.11 | 0.08 | 0.14 |
| text | 0.26 | 0.13 | 0.13 | 0.15 |
| attoparsec | 0.50 | 0.24 | 0.14 | 0.14 |
| bytestring builder | 0.08 | 0.06 | 0.05 | 0.07 |
| aeson, decode to `Value` | 0.80 | 0.31 | 0.23 | |
| aeson, decode to records | 0.99 | 0.56 | 0.26 | |
| aeson, encode | 0.80 | 0.38 | 0.19 | |

`ghc -O2` is the highest level that ghc has. On the same 70 programs it takes 0.95 of the
time of `-O1`: 46 are within 5 %, and treejoin (0.63), mate (0.7), kahan and queens (0.8)
gain most. What it adds is mainly call patterns, which `shsc build -O` does as well.
Against `-O2`, `shsc build -O` takes 1.10 and is faster in 24 programs. In both cases ghc's
libraries are the ones that come with it. `HOWS="ghc ghc-O2 ..." tools/speed.py` repeats this.

## The slowest programs

Seven programs took more than twice as long as with ghc. Time with `-O` in seconds:

| | before | now | ghc | what it was |
| --- | --- | --- | --- | --- |
| integrate | 0.128 | 0.061 | 0.032 | the sum of a list of nine elements written out in the program |
| gen_regexps | 0.266 | 0.141 | 0.073 | a call repeated in each round of a loop |
| exact-reals | 0.095 | 0.059 | 0.031 | greatest common divisors of large integers |
| x2n1 | 0.140 | 0.047 | 0.053 | complex numbers built on the heap |
| primes | 0.149 | 0.067 | 0.054 | returns that the processor predicts wrongly |
| cryptarithm2 | 0.170 | 0.127 | 0.057 | loops over lists of one element, in part |
| dom-lt | 0.241 | 0.256 | 0.099 | many small calls, open |

- **Returns.** Processors remember the last few dozen calls to predict where `ret` goes.
  Lazy evaluation often nests deeper: at 20 levels a program with nested filters was as
  fast as with ghc, at 30 it took 2.5 times as long for the same work. Generated code for
  AArch64 now returns with `br x30`, which another predictor takes care of. exp3_8, primes
  and ansi take half the time. Shallow recursion loses a little: tak 1.29, typecheck 1.1.
  Measured on one kind of processor only, from Apple. Code for x86-64 still uses `ret`.
- **Written-out lists.** A loop that is called with a list whose cells are all there, up to
  16, becomes its rounds.
- **The same in each round** (`hoist.rs`). A call that does not depend on the round moves in
  front of the loop. ghc does that too and keeps `[1 .. n]` in memory for it; a small test
  took 362 MB with ghc and 6 MB here. So lists made from numbers stay where they are, and
  nothing leaves loops with side effects.
- **Records** that a function of up to 36 nodes builds and the caller takes apart at once:
  the function is put in place.
- **`gcd` of large integers** uses Lehmer's algorithm, in the runtime.

None of this costs compile time that could be measured, and programs grow by 0.5 % at
most. Two large programs run as fast as before.

## Mistakes worth remembering

- **nofib is too small to show growth.** Its compile time and size did not change while two
  large programs became 40 and 50 % bigger and took 1.6 and 2.2 times as long to compile
  with `-O` (version 0.3.1). An overloaded function that calls itself at ever other types
  had a copy for each, and `INLINE` counted for functions of any size up to 150. Copies now
  share types that no instance depends on, and the limit is 70. Measure large programs too.
- **Moving bindings inwards needs a limit.** Thousands of bindings that use each other ended
  up in one function, which took clang minutes.
- Types matter even where code does not depend on them: a check of all definitions of 180
  packages after every pass (`SHSC_KEEP=1 shsc dump opt Main.hs`) found faults that no test
  program showed.

## Not done

- **Rewrite rules.** shsc ignores `RULES`. Without them ghc takes 1.75 times as long on the
  vector program, and shsc is between the two. At most a third is left to gain there, and
  about nothing on text and bytestring.
- **Fetching memory ahead in the collector** brought nothing.
- **Merging the parameters of parser steps** across small local functions brought nothing:
  what stands in between is mostly a call that may be expensive and must not be repeated.
- Open: results with several fields returned in registers where the function is too large to
  put in place, constants that are never freed, monads in continuation style (a formatter
  takes 2.2 times as long as with ghc, dom-lt 2.6 times).
