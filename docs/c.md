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
| `shsc link raylib` | find the library and add it to `c-libs` in `shsc.toml` |
| `shsc link "sqlite3@>=3.40"` | with the versions that will do; `@*` for any |
| `shsc link mine --cflags -I/opt/mine/include --libs "-L/opt/mine/lib -lmine"` | say where it is |
| `shsc link` | show what is linked and how it was found |
| `shsc unlink raylib` | remove it |

shsc asks `pkg-config`. If that does not know the library, it tries to link with
`-lNAME` in the usual places: `/usr`, `/usr/local` and `/opt/homebrew`. If that fails
too, nothing changes: `Could not find C library 'raylib' via pkg-config or -lraylib`.
The search is done again on every machine, so `shsc.toml` holds no paths unless you
give flags yourself. Relative paths in those start at the project.

What is part of every system, such as `math.h`, needs no `shsc link`.

`shsc.toml` and `shsc.lock` are described in [packages.md](packages.md).

## In a single file

A program of one file needs no project. Its import can say where the library is:

```haskell
import C "github.com/raysan5/raylib@6.2/raylib.h" as R
```

That is `github.com/USER/REPO@REF/HEADER`, with a tag, a branch or a commit as `REF`.
`shsc run`, `shsc build` and `shsci` fetch and build the library the first time, as
described under [C projects from source](#c-projects-from-source), and all your programs
share it. `examples/snake.hs` is a small game made like this: `shsc run snake.hs`.

- **The header** is one that the library installs, such as `raylib.h`, or else a path in the
  repository, such as `src/raylib.h`. If the library is in a folder of the repository, that
  comes before the `@`: `github.com/BLAKE3-team/BLAKE3/c@1.8.2/blake3.h`. The other headers
  that the file imports see the library as well, so `import C "raymath.h"` works next to it.
- **Without `@REF`** it is the highest version tag. shsc says once which one that is and what
  to write to keep to it.
- **There is no lockfile**, and nothing is written next to your file. What a tag or branch
  meant is remembered in `~/.shsc/refs`, so a program does not change by itself.
  `shsc fetch FILE.hs --update` looks again and says if a tag or branch has moved. On another
  machine a tag means what it means there; a commit is always the same.
- **One program has one version** of a library. If two of its files name different ones, the
  error shows both places.
- **In a project** `shsc.toml` decides. The import may still name the library, but it has to be
  linked there with the same `REF`; if it is not, the error gives the `shsc link` command.
- Options for the build, such as those below, need a project.

`shsc fetch FILE.hs` gets everything ahead of time, for example before you go offline.

## C files of your own

`import C` also takes a C file. It becomes part of the program and there is nothing to
link:

```haskell
import C "cbits/vec.c" as V
```

Everything in the file is in scope except `static` functions and variables.

With a header, or with several files, import the header and link the C:

```bash
shsc link ./cbits/vec.c
```

That writes `vec = {sources = ["cbits/vec.c"]}` under `c-libs`. Files given together make one
library. `shsc link ./cbits` takes a folder: all C files in it and in its `src`, also
those added later, without files that have a `main`. `shsc build`, `shsc run` and
`shsci` compile what changed, headers included, with `cc -O2`. Files that end in `.cpp`,
`.cc` or `.cxx` work too, if a C header describes them.

## C projects from source

```bash
shsc link github.com/raysan5/raylib@5.5
```

This fetches the repository at a tag, branch or commit, builds a static library with the
project's own build system and links with that, so nothing has to be installed and the
finished program does not need the library. Without `@REF` it is the highest version tag.
A folder works the same: `shsc link ./vendor/geo`.

shsc looks for these, in this order, and takes the first one:

| | |
| --- | --- |
| cmake | `CMakeLists.txt` |
| meson | `meson.build` |
| autotools | `configure`, also one written by hand; or `configure.ac`, from which it is made first |
| make | `Makefile` |
| none | the C files in the folder and its `src` are compiled, without those that have a `main`; if there are only headers, there is nothing to build |

So these need nothing more: raylib, zstd (cmake), fribidi, libepoxy (meson), libsodium, jq,
sqlite (autotools), Lua, LuaJIT, lz4 (make), stb, sds (none). If the tool is not installed,
the error says how to get it.

`shsc.lock` holds the commit and a hash of all files, and the commits of git submodules,
which are fetched too if they are on GitHub. On another machine `shsc install`, `build` or
`run` fetches and builds exactly that. Each library is built once per machine, in
`~/.shsc/c`, and all projects with the same version and options share it. A folder is built
again, only as far as needed, when a file in it changes. make and autotools work in a copy,
so nothing is written to your folder; paths that lead out of it do not work there.

### Options

| | in `shsc.toml` | |
| --- | --- | --- |
| `--build make` | `build = "make"` | another build system than the first: `cmake`, `meson`, `autotools`, `make` or `files` |
| `-DTESTS=OFF` | `cmake = {TESTS = "OFF"}` or `meson = {...}` | an option for cmake or meson |
| `--configure "--disable-asm"` | `configure = "--disable-asm"` | options for `configure` |
| `--make "lib CFLAGS=-O3"` | `make = "lib CFLAGS=-O3"` | targets and variables for make |
| `--library src/libx.a` | `library = ["src/libx.a"]` | the file to link with, if the build makes several |
| `--include src` | `include = ["src"]` | the folder with the headers |
| `--sources "sds.c"` | `sources = ["sds.c"]` | compile these files and leave out what else the project has |
| `--cflags`, `--libs` | the same | more flags, for compiling it and for linking with it |

Options for one build system also choose it. For everything else there are commands, which
a shell runs in a copy of the project. They can install to `$PREFIX`, or you name the
results:

```toml
[c-libs."github.com/user/odd"]
ref = "v1.0"
commands = ["scons static=1"]
library = ["build/libodd.a"]
include = ["include"]
```

On the command line that is `--command "scons static=1"`, once for each command.

### How a Makefile is understood

Makefiles have no standard. shsc runs `make`, then `make install` with `PREFIX` in its own
folder. Before that it lets make print what `install` would do. If that names a place in
the system or your home, it is not run, and `DESTDIR` is tried next. Without an install that
can be used, all `lib*.a` that were built count, with the headers of the project. If `make`
fails or makes none, the targets that end in `.a` are built. If there is no library at all,
the C files are compiled one by one. What still cannot be worked out is an error that says
which options to give.

Such a library does not say which libraries of the system it needs. shsc tries to link it
and adds those that the project used for its own programs. If the linker still misses
something, give it with `--libs`.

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
and its comment. Three commands lead from there to C, each to one place:

| | |
| --- | --- |
| Go to Definition | the Haskell side: the header as Haskell sees it. There, once more goes to the C code |
| Go to Implementation | the C code of the function |
| Go to Declaration | the header |

The Haskell side is a file that shsc makes from the header, with the type of everything
that `import C` brings into scope and the header's comments:

```haskell
-- | Draw a color-filled circle (Vector version)
-- C: void DrawCircleV(Vector2 center, float radius, Color color)
drawCircleV :: Vector2 -> Float -> Color -> IO ()
```

It is there to read and cannot be changed. A `foreign import` that you write yourself is
the Haskell side already: Go to Definition leads from a use to it, and from it to C.

shsc knows the C code of libraries that it builds: files of your own, folders and GitHub.
It is the code that was built, so of several files for different systems it opens the right
one, also if the build made that file. For libraries of the system, macros and types it opens
the header instead. Sources and headers in `~/.shsc` are read-only, as other projects use them too.

If the header or the library is missing, the import says so. A library from source shows
up there once `shsc install`, `build` or `run` has built it. After `shsc link` the open
files are checked again.

If an import names a library that is not there yet, a quick fix on it, `Fetch github.com/...`,
gets and builds it. The editor never does that by itself.

`import C` works in `shsci` too, with the libraries of the project it is started in.

## What is trusted

- Only the project's own `shsc.toml` gives extra flags to the compiler and the linker. If a
  package needs a C library, `shsc install` says so and names it, and you decide:
  `foo needs the C library bar; add it with 'shsc link bar'`.
- All build systems run scripts of the project that they build, with your rights. So only
  what your own `shsc.toml` lists or your own files import is built, never what a package asks
  for: a package that imports a header by its address is refused. An editor fetches and
  builds only when you choose that. Before you run a file from somebody else, look at its
  imports as you would look at the rest of it. `commands` go to a shell, and nothing else does.
- C sources of Haskell packages are compiled, and their code runs when your program does, as
  that of the package's Haskell modules does. No script of a package runs, see
  [C code in packages](packages.md#c-code-in-packages).
- Template Haskell splices are the exception: they run while compiling, with your rights, also those
  in packages. See [Splices run code while compiling](splices.md#splices-run-code-while-compiling).
- Only flags that shsc knows are accepted in `cflags` and `libs`: those that say where things are
  and how the code is to be read. Others, such as `-fplugin` or `-o`, could load code into the
  compiler or write files, and are refused, also when they come from `shsc.toml`. An editor uses them too.
- clang, pkg-config and the linker are started without a shell.
- A header is only parsed when a file is opened in an editor. A library's code runs
  when your program does, and in `shsci`.
