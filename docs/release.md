# Making a release

A release is a tag `vVERSION` here, a GitHub release with the VS Code extension, and
a new version in the Homebrew tap, `gloomweaver/homebrew-tap`. These steps are done by
hand for now. Each is one command, so that CI can take them over. The commands of
steps 2 to 4 need `VERSION=0.2.0` or so in the shell.

1. **Version.** It stands in one place, `version` in `Cargo.toml`. Change it, run
   `cargo check` (which updates `Cargo.lock`) and the tests, commit, and push `main`.
   The first release needs no change, as the version is 0.1.0 already.

2. **Tag** that commit:

   ```bash
   git tag -a "v$VERSION" -m "shsc $VERSION" && git push origin "v$VERSION"
   ```

   A tag that is out is never moved: the formula names its commit too, and Homebrew
   stops when they differ.

3. **GitHub release**, with the extension. `pack.sh` takes the version from
   `Cargo.toml`, so both always have the same one. It needs Node, pnpm and Python 3.11.

   ```bash
   editors/vscode/pack.sh && gh release create "v$VERSION" --verify-tag --generate-notes editors/vscode/shsc.vsix
   ```

4. **Homebrew tap.** This writes the new tag and its commit into `Formula/shsc.rb`.
   Run it in the shsc repository, on a machine with Homebrew and the tap:

   ```bash
   brew bump-formula-pr --write-only --commit --tag="v$VERSION" --revision="$(git rev-parse "v$VERSION^{commit}")" gloomweaver/tap/shsc
   ```

   Then try it, and push the tap:

   ```bash
   brew reinstall --build-from-source gloomweaver/tap/shsc && brew test gloomweaver/tap/shsc
   ```

   ```bash
   git -C "$(brew --repository gloomweaver/tap)" push
   ```

People get it with `brew update && brew upgrade shsc`.
