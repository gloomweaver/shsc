# Making a release

A release is a tag `vVERSION`. GitHub Actions then tests it, builds an archive for each
system and the VS Code extension, and publishes them (`.github/workflows/ci.yml`). The
Homebrew tap, `gloomweaver/homebrew-tap`, is updated by hand for now.

1. **Version.** It stands in one place, `version` in `Cargo.toml`. Change it and run
   `cargo check`, which updates `Cargo.lock`. Write what is new to
   `docs/releases/vVERSION.md`. Run `tools/packages-check/run.sh`, on Linux and
   on a Mac, which compares programs with many packages with GHC. Commit, push `main` and wait until its checks are green.

2. **Tag** that commit, here for version 0.3.0:

   ```bash
   git tag -a v0.3.0 -m "shsc 0.3.0" && git push origin v0.3.0
   ```

   A tag that is out is never moved: Homebrew checks the archives against their
   checksums.

   GitHub's Macs can be busy for long, and the release waits for them. When that takes
   too long, cancel the run and publish by hand with `gh release create`: the Linux
   archives and the extension of the checks of `main`, an archive that `tools/package.sh`
   made on a Mac from a clean checkout of the tag, and `SHA256SUMS`.

3. **Homebrew tap**, once the release is there. In a checkout of the tap, this takes the
   checksums from the release, writes them into `Formula/shsc.rb`, and adds
   `Formula/shsc@VERSION.rb`, which stays at this version. Never remove one of those:

   ```bash
   ./update.sh 0.3.0 && git add Formula && git commit -m "shsc 0.3.0" && git push
   ```

People get it with `brew update && brew upgrade shsc`.

`tools/package.sh` builds the archive for the machine it runs on, and
`editors/vscode/pack.sh` the extension.
