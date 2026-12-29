# Packages

```
shsc get split                                    newest version from Hackage
shsc get split@0.2.3    or  "split@>=0.2 && <1"   a version, or a range
shsc get https://hackage.haskell.org/package/split-0.2.5
shsc get github.com/user/repo[/dir][@ref]         a tag, branch or commit
shsc get split@none                               remove it
shsc get          shsc get -u                     fetch everything; move to newer versions
shsc build        shsc run [ARGS]                 the project's main program
shsc pkg list | why P | modules P | verify | update | clean
```

`shsc get` in a directory without a project starts one.

## Files of a project

`shsc.mod` is written by people. `shsc get` only touches the `require` lines.

```
name hello
version 0.1.0
main app/Main.hs             -- if not Main.hs, app/Main.hs or src/Main.hs
source src                   -- if not src and the top directory
extensions LambdaCase CPP    -- on in every module

require split ^>=0.2.5
require github.com/user/repo v1.2
flag split +fast
```

`shsc.lock` is written by shsc: the exact version of every package, direct or not,
with its flags and the SHA-256 of its archive, its `.cabal` file and its files. Keep
both files in version control. With a lockfile, a build needs no index and no
decisions: it fetches what the machine lacks, checks it and compiles.

## One copy on each machine

Everything is in `~/.shsc` (or `SHSC_HOME`). A package is unpacked once into
`store/NAME-VERSION-HASH`, read-only, and all projects read it from there. The hash
is of the files, so an entry never changes and the same files are never there twice.
Finished entries appear by renaming, so stopping a download, or two at the same time,
does no harm. `shsc pkg verify` hashes everything again.

## What is trusted

- Connections are HTTPS only. The Hackage index must have the hash in
  `snapshot.json`, and that file the hash in `timestamp.json`. Hackage signs these
  with ed25519; **shsc does not check the signatures**, because that needs another
  crate. So the trust is in TLS and hackage.haskell.org, not in Hackage's keys.
- An archive must have the SHA-256 that the index states. It is checked before the
  archive is opened.
- GitHub publishes no hashes. The first fetch is trusted; from then on the files must
  have the hash in the lockfile.
- Archives cannot write outside of their directory, no links are ever created, and
  size and number of files are limited.
- No code of a package runs when it is fetched or built: no `Setup.hs`, no
  `configure`, no hsc2hs, alex or happy. `shsc get` says when a package has them.

## Choosing versions

Go takes the lowest version that everyone accepts. It needs no search, because Go
modules have no upper bounds. Hackage packages have them, so the lowest version for
one can be too high for another, and lower bounds are rarely tested. shsc therefore
searches, newest first, with conflict-directed backjumping. Stability comes from the
lockfile: versions in it are kept until someone asks for others.

- There is one version of each package in a program.
- Automatic flags are part of the search, manual ones are not. `flag` sets either.
- `base`, `ghc-prim` and the like come with shsc, with the versions of GHC 9.10.3,
  which is also what `impl(ghc)` and `__GLASGOW_HASKELL__` say. `containers`, `array`
  and `pretty` do too, unless some package needs another version.

`tools/cabal-check.py` compares the resolver with cabal's.

## What is compiled when

shsc compiles whole programs, so there is no compiled form of a single package to
share. What is shared is `build/`: the finished program, keyed by the compiler, the
options, the packages with their flags, and the contents of every file that was read
or looked for. Nothing changed means the program is copied. Programs that were not
used for a month are removed.
