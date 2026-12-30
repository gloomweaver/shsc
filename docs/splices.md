# Template Haskell

Quotes (`[| ... |]`), splices (`$(...)`, `$$(...)`), quasi-quotes and `reify` work, with the
`Language.Haskell.TH` of template-haskell.

```haskell
{-# LANGUAGE TemplateHaskell #-}
import Language.Haskell.TH

primes :: [Int]
primes = $(listE [litE (integerL p) | p <- [2 .. 50], and [p `mod` d /= 0 | d <- [2 .. p - 1]]])
```

## Splices run code while compiling

A splice is a program that runs when the file is **compiled**, not when the finished program
runs. It can do what you can: read and write files, start programs, use the network
(`runIO`). That holds for GHC as well, and for the packages that your project uses:
`shsc build`, `shsc run` and `shsci` run the splices in their modules too. So look
at a file from somebody else before you compile it, not only before you run it.

These do not run splices:

- **`shsc lint` and the editor**, neither for your own files nor for the modules of packages. They only look at
  the names inside a splice. What it would give is unknown to them, so they accept names that it may define, also
  those that a module of a package defines that way, and keep quiet about missing instances in such a project.
  The price is that a wrong name from such a module is not reported there: `shsc build` reports it.
- **`shsc install`** and the other commands that fetch packages.

`shsc fmt` leaves files with splices alone.

## How it works

All splices of a module are compiled to one program, in the way that every other program is.
It runs, sends back the code for each splice as text, and that text takes the place of
the splice before the module is checked. `SHSC_SPLICES=DIR` writes the resulting modules to `DIR`.

As in GHC, a splice can use what other modules define, but not what its own module does, except in
quotes and names (`'f`, `''T`). `reify` knows the declarations above the last splice of declarations
(such as `return []`) before it.

The result is kept, so splices only run again if their module changes, a module that it
imports, or a file that they read. That needs no `addDependentFile`. Splices that do anything else
outside of the program run in each build: look at the time or the environment, write files, print
something or start programs.

## Differences from GHC

- Names from the base library say `Shsc.Base` where GHC says `GHC.Types` or `GHC.Base`,
  which shows in `pprint` and `show`.
- Pragmas in `[d| ... |]` are dropped.
