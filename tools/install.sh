#!/bin/bash
# Builds this checkout and installs it as `shc` and `shci` for the current user, apart
# from the checkout, so that work in progress does not get in the way.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd); to=$HOME/.local/share/shc
(cd "$root" && cargo build --release -q)
mkdir -p "$to" "$HOME/.local/bin"
rm -rf "$to/lib.new" && cp -r "$root/lib" "$to/lib.new"
rm -rf "$to/lib" && mv "$to/lib.new" "$to/lib"
cp "$root/target/release/shc" "$to/shc.new" && mv "$to/shc.new" "$to/shc"
printf '#!/bin/sh\nSHC_LIB=%s/lib exec %s/shc "$@"\n' "$to" "$to" > "$HOME/.local/bin/shc"
ln -sfn shc "$to/shci"
printf '#!/bin/sh\nSHC_LIB=%s/lib exec %s/shci "$@"\n' "$to" "$to" > "$HOME/.local/bin/shci"
chmod +x "$HOME/.local/bin/shc" "$HOME/.local/bin/shci"
echo "installed $(git -C "$root" log -1 --format='%h %s')"
