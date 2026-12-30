# Closing the gap to `ghc -O1`

What was tried in December 2026 to make compiled programs faster, what it brought and what
was not kept. nofib's programs, side by side in one run of `tools/speed.py`, 70 programs
over 10 ms, geometric mean of the run time relative to `ghc -O1` (GHC 9.10.3):

| | version 0.3.0 | four ideas and more | the slowest programs | programs with real libraries |
| --- | --- | --- | --- | --- |
| `shsc build` | 1.81 | 1.38 | 1.29 | 1.30 |
| `shsc build -O` | 1.54 | 1.15 | 1.04 | 0.995 |

With `-O`, about half of the 70 are faster than with ghc and one takes twice as long,
gen_regexps.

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
| cryptarithm2 | 0.170 | 0.091 | 0.063 | loops over lists of one element; functions that return functions |
| dom-lt | 0.241 | 0.196 | 0.135 | functions that return functions |

The last two were measured later than the rest, on a busier machine. Before the changes in
the next section they took 0.133 and 0.298 there.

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

## Programs with real libraries

nofib is level with `ghc -O1` by now (0.98 with `-O`, 1.31 in normal builds). Programs that
are built from libraries are not. Time and allocation with `-O`, relative to `ghc -O1`:

| | time before | time now | allocation before | allocation now |
| --- | --- | --- | --- | --- |
| aeson, decode and encode | 1.8 | 1.6 | 2.1 | 1.8 |
| attoparsec | 2.0 | 1.6 | 2.2 | 1.4 |
| a formatter, parser in continuation style | 2.2 | 1.5 | 2.6 | 1.8 |

`ghc -O2` is no faster than `-O1` on these three. The machine was busy, so differences
below 5 % mean nothing. The cause that they share is allocation. Six things
made up a part of it, and three more follow below:

- **Functions that return functions.** `\x -> let k = \y -> .. in \s -> ..` takes `x` and `s`
  at once, if what is in between costs no more than its memory. Monads made of functions
  consist of this. It gave the most: a quarter of what the formatter allocated in total went
  away with this and the next one, and dom-lt and cryptarithm2 became a third faster.
- **`INLINE` in instances that need other instances**, such as `>>=` of `StateT` over a parser.
  The pragma was lost when the dictionary was put together.
- **A box that was taken apart is used again** where the same one would be built.
- **Partial applications under a name** are seen through. Not so if an argument is a
  dictionary: a default method such as `index` for pairs then came apart into two calls at each
  use, which made simple 9 % slower until it was found.
- **Strictness analysis runs a second time**, after lambda sets and call patterns with `-O`.
  What these two take apart leaves loops that pass numbers in boxes. It gave 2 % on nofib,
  solid a quarter. A third run gained in aeson what it lost elsewhere.
- **Functions behind a type parameter, or behind a binding.** A text builder is
  `/\r -> \k -> ..`, often with something bound first. Neither was put where it is used, so
  each builder was made in memory and called as an unknown function. aeson and the formatter
  became 7 % faster.

The last two make programs smaller, by 2 to 10 % in these three. The formatter's is 7 % larger
than before all of this. Up to C, the optimiser takes 3 to 4 % longer.

Results of `IO` functions without their box (`Ret# (I# n)` as `Ret# n`) changed nothing in the
70 programs of nofib nor here, and were dropped.

Three more steps, the second one in normal builds too, measured with `-O` against the state
after the ones above:

- **What a known function captures, in place of the function, for local functions too.** The
  pass for functions at the top level (Lambda Set Specialization) did not look at local ones.
  Parsers joined with `<$>` and `<*>` consist of them, and stored a delayed call in each
  record. attoparsec became 9 % faster.
- **Join points take a parameter apart also after some arithmetic**, not only as the first
  thing they do. aeson allocates 3 % less.
- **Lambda lifting** (Graf and Peyton Jones, "Selective Lambda Lifting"). A local function that
  is only called, with all its arguments, becomes one at the top level that gets what it
  captured as parameters. Not if they do not fit into seven registers, or if another object
  would have to hold more. aeson and the formatter became 2 % faster, and programs a little
  smaller. queens allocates a quarter less, but takes 5 % longer. A limit of five, as in ghc,
  was no better.

nofib went from 0.987 to 0.979 with these three, in one run side by side.

### What a larger change would have to do better

The question was whether an intermediate language of our own below Core would close the rest.
Seconds before these changes, divided into the collector and everything else:

| | ghc: collector | rest | shsc: collector | rest | share of the collector in the gap |
| --- | --- | --- | --- | --- | --- |
| aeson | 0.052 | 0.104 | 0.102 | 0.175 | 41 % |
| attoparsec | 0.036 | 0.054 | 0.122 | 0.114 | 59 % |
| formatter | 0.018 | 0.078 | 0.036 | 0.164 | 17 % |

- **It would have to allocate about half as much.** That is decided in Core, before C or
  Cranelift is chosen. A language below Core that takes over the same closures, thunks and
  boxes would not change it. In aeson 23 million objects were boxes, 20 million list cells,
  14 million thunks that were evaluated later (ones that strictness analysis could avoid at
  best), 12 million functions and 6 million partial applications.
- **What it could do**: return several fields in registers from functions that are too large to
  be put in place, and pass numbers without a box to functions that are not known. Both aim
  at the boxes. How many of them that would remove has not been measured, and should be
  before anyone starts.
- **The collector is a separate matter.** It takes about 1.5 times as long as ghc's for each MB
  that it copies. A shorter path for objects that need no copying gained 5 % at most.
- In aeson the allocation is spread over dozens of functions, the largest with 6 %. Gaps still
  turned up when its phases were compared with ghc's one by one: encoding, which hardly needs
  the collector, was the furthest behind.

So far each gap that was found was a missing step in the optimiser for Core, and closing it
helped both kinds of builds. That is the cheaper way as long as such gaps turn up.

## Mistakes worth remembering

- **Normal builds work on parts of a program.** A function of another part may have no body to
  look at. A mistake there went past all tests and packages, and only showed when a splice in
  one of pandoc's packages was run.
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
  put in place, constants that are never freed, and the collector's time for each MB.
