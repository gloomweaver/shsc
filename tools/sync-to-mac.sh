#!/bin/bash
# One-way copy of the VM repo's committed files and history to the Mac folder.
# Files are only copied; nothing is run or built on the Mac. Stops when the
# folder holds edits or commits that the last sync did not write. The Mac
# repo's own config, HEAD, hooks and other branches are never touched.
set -euo pipefail
D=/Users/kirillkhramkov/repos/haskell-2.0
vm() { orb -m haskell2-dev bash -c "$1"; }
main=$(cat "$D/.git/refs/heads/main" 2>/dev/null || true)
# A main of its own counts more than one among the packed refs.
[ -s "$D/.git/refs/heads/main" ] || { echo "Mac repo has its main only in packed refs, look first"; exit 1; }
[ "$(cat "$D/.git/HEAD")" = "ref: refs/heads/main" ] || { echo "another branch is checked out on the Mac"; exit 1; }
(cd "$D" && COPYFILE_DISABLE=1 tar cf - --exclude ./.git .) | vm "
  set -e; mkdir -p ~/sync/last; rm -rf ~/sync/cur; mkdir ~/sync/cur; tar --warning=no-unknown-keyword -xf - -C ~/sync/cur
  find ~/sync/cur -name .DS_Store -delete
  diff -rq ~/sync/last ~/sync/cur || { echo 'LOCAL EDITS on the Mac, not syncing'; exit 1; }
  [ '$main' = \"\$(cat ~/sync/main 2>/dev/null)\" ] || { echo 'LOCAL COMMITS on the Mac, not syncing'; exit 1; }"
vm 'set -e; rm -rf ~/sync/new ~/sync/git; git clone -q -b main --no-hardlinks ~/ghs ~/sync/new
  mkdir ~/sync/git; cd ~/sync/new; mv .git/objects .git/index ~/sync/git/; rm -rf .git
  (cd ~/sync/last; find . -type f | sort) > ~/sync/old.lst; find . -type f | sort > ~/sync/new.lst'
vm 'comm -23 ~/sync/old.lst ~/sync/new.lst' | while IFS= read -r f; do
  rm -- "$D/$f"
  # Folders that this leaves empty; rmdir refuses all others.
  d=$(dirname "$f"); while [ "$d" != . ] && rmdir -- "$D/$d" 2>/dev/null; do d=$(dirname "$d"); done
done
vm 'cd ~/sync/git && tar cf - objects' | tar xkf - -C "$D/.git"
vm 'cd ~/sync/new && tar cf - .' | tar xf - -C "$D"
vm 'cd ~/sync/git && tar cf - index' | tar xf - -C "$D/.git"
vm 'cat ~/ghs/.git/refs/heads/main' > "$D/.git/refs/heads/main"
vm 'rm -rf ~/sync/last ~/sync/cur ~/sync/git; mv ~/sync/new ~/sync/last; cat ~/ghs/.git/refs/heads/main > ~/sync/main; git -C ~/ghs log --oneline -1 main'
