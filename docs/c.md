# C libraries

```haskell
import C "raylib.h" as RL

main :: IO ()
main = do
  RL.initWindow 800 600 "shsc + raylib"
  RL.setTargetFPS 60
  loop
  RL.closeWindow
```

`import C "header.h" as X` reads a C header and brings all it declares into scope under
`X`. The source file does not say which library that is. The project does:

```bash
shsc link raylib
```

This needs clang, which reads the header.

## Linking

| | |
| --- | --- |
| `shsc link raylib` | find the library and add it to `c-libs` in `shsc.yaml` |
| `shsc link "sqlite3@>=3.40"` | with the versions that will do; `@*` for any |
| `shsc link mine --cflags -I/opt/mine/include --libs "-L/opt/mine/lib -lmine"` | say where it is |
| `shsc link` | show what is linked and how it was found |
| `shsc unlink raylib` | remove it |

shsc asks `pkg-config`. If that does not know the library, it tries to link with
`-lNAME` in the usual places: `/usr`, `/usr/local` and `/opt/homebrew`. If that fails
too, nothing changes: `Could not find C library 'raylib' via pkg-config or -lraylib`.
The search is done again on every machine, so `shsc.yaml` holds no paths unless you
give flags yourself. Relative paths in those start at the project.

What is part of every system, such as `math.h`, needs no `shsc link`.

`shsc.yaml` and `shsc.lock` are described in [packages.md](packages.md).

## Names

| C | Haskell |
| --- | --- |
| `InitWindow`, `sqlite3_open` | `initWindow`, `sqlite3_open`: only the first letter changes |
| `struct color`, `Color` | the type and constructor `Color` |
| fields `x`, `y` of `Vec` | `vec_x`, `vec_y` |
| `RED`, in an enum or `#define` | `RED`, which also works as a pattern |
| the function pointer type `callback` | `Callback`, with `mkCallback` to make one from a Haskell function |

A keyword of Haskell gets a `_`, so the function `type` is `type_`. If `Length` and
`length` are both there, the first becomes `length'`.

Without `as X`, the name in front is that of the header, so `import C "string.h"` gives
`String.strlen`. With a list, `import C "x.h" (Vec (..), vec_add)`, the names in it need
no prefix.

## Types

| C | Haskell |
| --- | --- |
| `int`, `unsigned char`, `short`... | `CInt`, `CUChar`, `CShort`... |
| `long`, `size_t` and others of 64 bits | `Int`, or `Word` if unsigned |
| `float`, `double`, `bool` | `Float`, `Double`, `Bool` |
| an enum | another name for `CInt` or `CUInt`, with constants |
| a struct | a record, which is passed and returned by value |
| `T *`, `void *`, a struct that the header does not define | `Ptr T`, `Ptr a`, `Ptr T` |
| `const char *` as an argument | a `String`, which C sees as UTF-8 until the function returns, or a `Ptr CChar` |
| arrays in a struct | lists |

Numbers in the source fit all of them, and constants such as `RL.KEY_A` or
`SQL.SQLITE_VERSION_NUMBER` fit any number type. For a variable of type `Int`, write
`fromIntegral`.

What has no counterpart is left out: macros with arguments, `long double`, and types
like SIMD vectors. Of a function with `...`, such as `printf`, only the fixed arguments
can be given, so a format string must not ask for more.

## IO

Every C function has an `IO` result, because a header does not say what a function
does. Structs and constants are plain values.

For a function that depends on nothing but its arguments, such as those of `math.h`,
`pureC` takes the result out:

```haskell
import C "math.h" as M

hyp :: Double -> Double -> Double
hyp x y = pureC (M.hypot x y)
```

`pureC :: IO a -> a` is there in every file with an `import C`. **It is safe only if the
function changes nothing and reads nothing that can change.** The call happens when the
value is needed: maybe never, maybe twice, and in any order. So it is wrong for anything
that draws, writes, allocates, keeps state or reads through a pointer to memory that is
still written to. `shsc lint` warns when the function returns `()`, since then it can
only be there for its effect; it cannot see the other cases.

An ordinary `foreign import ccall "hypot" hypot :: Double -> Double -> Double` still
works as well, with the type you give it.

## In the editor and at the prompt

The language server completes after `X.`, shows the Haskell type with the C declaration
and its comment, and goes to the definition in the header. If the header or the library
is missing, the import says so. After `shsc link` the open files are checked again.

`import C` works in `shsci` too, with the libraries of the project it is started in.

## What is trusted

- Only the project's own `shsc.yaml` gives flags to the compiler and the linker. If a
  package needs a C library, `shsc install` says so and names it, and you decide:
  `foo needs the C library bar; add it with 'shsc link bar'`.
- Flags that could load code into the compiler or write files, such as `-fplugin` or
  `-o`, are refused, also when they come from `shsc.yaml`. An editor uses them too.
- clang, pkg-config and the linker are started without a shell.
- A header is only parsed when a file is opened in an editor. A library's code runs
  when your program does, and in `shsci`.
