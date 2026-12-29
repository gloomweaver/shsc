#!/bin/bash
# Builds this checkout and installs it as `ghs` and `ghsi` for the current user, apart
# from the checkout, so that work in progress does not get in the way.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd); to=$HOME/.local/share/ghs
(cd "$root" && cargo build --release -q)
mkdir -p "$to" "$HOME/.local/bin"
rm -rf "$to/lib.new" && cp -r "$root/lib" "$to/lib.new"
rm -rf "$to/lib" && mv "$to/lib.new" "$to/lib"
cp "$root/target/release/ghs" "$to/ghs.new" && mv "$to/ghs.new" "$to/ghs"
printf '#!/bin/sh\nGHS_LIB=%s/lib exec %s/ghs "$@"\n' "$to" "$to" > "$HOME/.local/bin/ghs"
ln -sfn ghs "$to/ghsi"
printf '#!/bin/sh\nGHS_LIB=%s/lib exec %s/ghsi "$@"\n' "$to" "$to" > "$HOME/.local/bin/ghsi"
chmod +x "$HOME/.local/bin/ghs" "$HOME/.local/bin/ghsi"
echo "installed $(git -C "$root" log -1 --format='%h %s')"
