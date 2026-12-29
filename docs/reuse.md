# Reusing memory in place: an experiment

When nobody else holds a value, updating it can write into its old memory instead of
taking new memory. The program can't tell. This was tried in shsc in December 2026.
**It works, and it is not worth having on**: programs built around one map or one loop
over records get 6 to 36 % faster, nofib as a whole stays where it was. The code is on
the branch `reuse`, off unless `SHSC_REUSE` is set. Two changes to the library came out
of it and are in the normal build.

## Result

`-O` builds, best of 3 to 12 interleaved runs, VM not completely idle, so differences
of a few percent for one program mean nothing.

| | without | with |
| --- | --- | --- |
| nofib, 67 programs over 20 ms, run time, geometric mean | 1 | 0.996 |
| nofib, allocated memory, 68 programs, median | 1 | 0.99 |
| nofib, allocated memory, all together | 1 | 0.97 |
| nofib, time in the collector, all together | 1.05 s of 8.1 s | 1.00 s of 8.0 s |
| compile time with `-O`, 82 programs | 67.1 s | 69.8 s, of which the analysis 2.8 s |

Nofib programs with the largest savings of memory: kahan 57 %, lcss 29 %, treejoin 12 %,
integer 12 %. Of these only treejoin (about 8 % faster) and integer (about 5 %) were
faster in both measurements; lcss was slower in one and faster in the other.

Programs written for this, in `tests/reuse` on the branch:

| Program | Run time | Allocated memory |
| --- | --- | --- |
| `Data.Map` adjust in a loop | 0.64 | 0.22 |
| `Data.Map` in a loop | 0.65 | 0.13 |
| list reversed and mapped over and over | 0.76 | 0.43 |
| `Data.Set` insert, delete, member | 0.81 | 0.42 |
| record as the state of a loop | 0.84 | 0.05 |
| `Data.Map.Strict` counters | 0.88 | 0.00 |
| `Data.Map` insert, large map | 0.88 | 0.32 |
| `Data.Set` and `Data.Map`, taking entries out | 0.94 | 0.69 |
| maps that share parts | 1.0 | 0.99 |

One measurement of the large map gave 1.4, two others 0.87 and 0.88.

## Why so little

- **Dead objects are free here.** The collector copies what is alive, so an object that
  dies young costs only its allocation, which is a few instructions. Reuse saves those
  and some cache misses. In a system that counts references each dead object costs a
  `free`, and there the published gains are large.
- **The collector takes little time.** 13 % of nofib's run time, 5 % in the median
  program, and mostly for data that is alive.
- **Few objects qualify.** About 15 % of the allocated words in the median nofib program
  are made while an object of the same size dies in the same function. Proof that nobody
  else holds it exists for 1.4 % in the median and 11 % on average, the programs of the
  second table included. Thunks are 42 % of what nofib allocates, and most data passes
  through one.

## Avoiding allocation instead

The analysis found two places where the library allocated for nothing. Fixing them helps
the normal build:

- `Data.Set` and `Data.Map` took out the smallest entry through lazy pairs. Without
  those, the program that takes entries out runs in 0.071 s instead of 0.089 s, and the
  one with set operations in 0.055 s instead of 0.062 s.
- `fromList` and its relatives went through `foldl'` with an unknown function. They are
  plain loops now.

The general form of the second is an optimizer matter: a loop like `foldl' step` is not
specialised to `step`. That was not measured beyond these functions. It would help more
programs than reuse, as far as can be guessed from these two.

## How it works

1. `back::reuse` finds candidates: a case takes an object apart, nothing after it uses
   the object, and an object of the same size is made on the way. The new object may
   also be made by a small function called at the end, which then gets a copy with the
   memory as one more argument. That is how `balance` reuses the node.
2. `back::unique` proves that the object has one reference. It looks at the whole
   program and gives each variable the fact "nobody else has this, except behind these
   fields", starting from the best and getting worse until nothing changes. A reuse that
   proves impossible is taken out and the analysis begins again without it.
3. The C code asks at run time whether the old object is in the nursery, and allocates
   if not. Old objects are never overwritten, so the barrier for pointers from old to
   young objects is not needed.

Reference counts, as in Koka and Lean, were not an option: every copy of a pointer would
pay for them, and the collector exists already.

Things that make a value count as shared: being passed to an unknown function, captured
by a function that may run more than once, stored in a mutable variable or an array,
or being a constant.

## How it was checked

`SHSC_REUSE=count` builds a program that does not reuse but notes every object that
would be overwritten, and reports any later access as `WRONG`. Run with `SHSC_GC_OFF=1`,
so that addresses stay the same. It found every mistake in the analysis so far, the last
one in two nofib programs: a call that had been changed back to the original function
was not counted for that function.

At the end: no wrong reuse in 82 programs of nofib and `tests/reuse` and in the 36 of
`tests/run`. With `SHSC_REUSE=on`, `tests/run` passes, also with `SHSC_GC_STRESS` 1 and
2; nofib passes 74 of 75 (GHC doesn't compile the other); GHC's tests pass 337 of 348, the
same ones as without. gen_regexps needs more memory than the check allows without a
collector, so there only the first 390 of its 500 rounds were checked.

## If somebody returns to this

- It would pay with programs that live in one large map or array of records. Then an
  option for a program would be better than a default.
- Objects in the old generation could be overwritten too, with the barrier. The large
  map still allocates 144 of 446 MB, partly for that reason. Not tried.
- Only `-O` has it. Cranelift does not.

## Reading

Perceus (Reinking, Xie, de Moura, Leijen, 2021), Reference Counting with Frame Limited
Reuse (Lorenzen, Leijen, 2022), Counting Immutable Beans (Ullrich, de Moura, 2019).
Perceus itself expects a tracing collector to do better where many objects die young and
reuse does not apply.
