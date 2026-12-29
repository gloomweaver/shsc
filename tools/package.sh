#!/bin/bash
# Builds the archive of a release for this machine: dist/shsc-VERSION-SYSTEM-CPU.tar.gz.
# It holds the program with its library next to it, which is where it looks.
set -euo pipefail
cd "$(dirname "$0")/.."
version=$(sed -n '/^\[workspace.package\]/,/^\[/s/^version = "\(.*\)"/\1/p' Cargo.toml)
case $(uname -s) in Darwin) system=macos ;; Linux) system=linux ;; *) echo "no releases for $(uname -s)"; exit 1 ;; esac
case $(uname -m) in arm64 | aarch64) cpu=arm64 ;; x86_64) cpu=x86_64 ;; *) echo "no releases for $(uname -m)"; exit 1 ;; esac
name=shsc-$version-$system-$cpu
CARGO_PROFILE_RELEASE_DEBUG=${CARGO_PROFILE_RELEASE_DEBUG:-false} cargo build --release --locked -p shsc
rm -rf "dist/$name" && mkdir -p "dist/$name"
cp target/release/shsc "dist/$name/"
ln -s shsc "dist/$name/shsci"
cp -R lib docs editors/nvim LICENSE README.md "dist/$name/"
tar -czf "dist/$name.tar.gz" -C dist "$name"
echo "dist/$name.tar.gz"
