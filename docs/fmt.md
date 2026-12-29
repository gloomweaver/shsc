# shsc fmt

```bash
shsc fmt            # every .hs file below the current folder, in place
shsc fmt --check    # changes nothing; lists files not in the style and fails
shsc fmt -          # standard input to standard output
```

There is one style and nothing to configure.

- Your line breaks stay. Everything else about white space is set for you.
- Code moves in by two columns for each level. `then` and `else` are below `if` by
  two, `in` is below `let`, guards are below the first guard, and constructors have
  their `|` below the `=`.
- A block that starts on the line of its `do`, `let`, `where` or `of` stays there and
  its items line up with the first one.
- A line that starts with a comma lines up with its bracket.
- One space around operators and after commas, none inside round and square brackets,
  one inside braces. Extra spaces that lined things up go away.
- At most one blank line in a row.

## What it promises

Before a file is written, the new text is read back and compared: the same tokens, the
same syntax tree, the same comments in the same places, and formatting it again must
change nothing. If any of that fails, the file stays as it is and you see why.

Files with a syntax error stay as they are, and so do files that use CPP, QuasiQuotes,
Arrows or MultilineStrings. `a.b` and `$x` without spaces stay without them, because
record dots and Template Haskell give them another meaning.

`cargo run --release -p syntax --example fmtall PATH...` tries it on a folder without
writing anything.
