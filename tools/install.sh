#!/bin/bash
# Builds this checkout and installs it as `shsc` and `shsci` for the current user, apart
# from the checkout, so that work in progress does not get in the way.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd); to=$HOME/.local/share/shsc
(cd "$root" && cargo build --release -q)
mkdir -p "$to" "$HOME/.local/bin"
rm -rf "$to/lib.new" && cp -r "$root/lib" "$to/lib.new"
rm -rf "$to/lib" && mv "$to/lib.new" "$to/lib"
cp "$root/target/release/shsc" "$to/shsc.new" && mv "$to/shsc.new" "$to/shsc"
printf '#!/bin/sh\nSHSC_LIB=%s/lib exec %s/shsc "$@"\n' "$to" "$to" > "$HOME/.local/bin/shsc"
ln -sfn shsc "$to/shsci"
printf '#!/bin/sh\nSHSC_LIB=%s/lib exec %s/shsci "$@"\n' "$to" "$to" > "$HOME/.local/bin/shsci"
chmod +x "$HOME/.local/bin/shsc" "$HOME/.local/bin/shsci"
echo "installed $(git -C "$root" log -1 --format='%h %s')"
