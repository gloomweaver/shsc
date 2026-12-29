# shsc fmt

```bash
shsc fmt            # every .hs file below the current folder, in place
shsc fmt --check    # changes nothing; lists files not in the style and fails
shsc fmt -          # standard input to standard output
```

There is one style and nothing to configure. It is the style of
[Ormolu](https://github.com/tweag/ormolu) 0.9, whose layout rules this formatter
follows (Ormolu is by Mark Karpov and Tweag I/O, under a BSD licence).

- What you have on one line stays on one line, however long it is.
- Once something is broken anywhere, each of its parts gets a line of its own: every
  item of the list, every argument, every field, every operand.
- Commas are at the ends of lines. A broken list starts below `names =`.
- Code moves in by two columns for each level.
- Pragmas and imports are sorted, and imports of the same module are put together. The
  LANGUAGE pragmas get a line each.
- One blank line between top level declarations; a signature stays with its function.

```haskell
names = [ "a"
        , "b", "c" ]

names =
  [ "a",
    "b",
    "c"
  ]
```

## What it promises

Before a file is written, the new text is read back and compared: the same program, the
same comments, and formatting it again must change nothing. If any of that fails, the
file stays as it is and you see why.

Files with a syntax error stay as they are. So do files that use

- CPP, QuasiQuotes, Arrows, MultilineStrings or RecursiveDo, which the parser of shsc
  does not read;
- splices, OverloadedRecordDot, OverloadedLabels, QualifiedDo, NegativeLiterals,
  LexicalNegation, ExtendedLiterals, HexFloatLiterals or NondecreasingIndentation, where
  spaces mean more than the parser of shsc sees.

## Where it differs from Ormolu

On purpose:

- The text of comments is never changed. Ormolu turns `-- ^ text` behind an item into
  `-- | text` before it, and puts a backslash into comments like `-- * this` that
  documentation tools would misread.
- What is inside a pragma stays as it is, apart from the case of its name and spaces in
  pragmas of one line. Ormolu lays out RULES, SPECIALISE, WARNING and MINIMAL anew, and
  spells INLINABLE as INLINEABLE.
- Nothing is added or left out: `infix +++` does not become `infix 9 +++`, and
  `data T where` keeps its `where`. The one exception is Ormolu's too: in a class or an
  instance, `type family F a` becomes `type F a` and `type instance F a` becomes `type F a`.
- Where Ormolu needs several runs until nothing changes, `shsc fmt` does them in one.
- A `case` in braces on one line keeps the braces it needs. Ormolu loses them, notices,
  and refuses the file.
- `import C "x.h"` comes after the other imports. Ormolu does not know it.

Ormolu knows the fixities of operators from many packages; `shsc fmt` knows those of
base and of a few common packages, and takes any other operator as `infixl 9`, which is
what Ormolu does with one that it does not know.

`tools/ormolu-check.py PATH...` compares the two, and
`cargo run --release -p syntax --example fmtall PATH...` tries `shsc fmt` on a folder
without writing anything. `tools/fmt-check.py` asks GHC whether the program is the same.
