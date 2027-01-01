#!/usr/bin/env bash
# Publish the ant viewer from a COMMIT, never from the working tree.
#
# The service ants-worker-view runs in ~/storage/ants-viewer/current, a symlink
# to a release directory made here: `git archive` of one commit, the engine
# taken from the git pin in deps.edn (not from ../futon2), and the two page
# scripts built from that same commit. An edit in ~/code/futon2a therefore
# shows on /wip/ants/ only after this script is run again.
#
# Usage: scripts/publish-ant-viewer.sh [commit]     (default: HEAD)
# It restarts the service; a run in progress on the page is lost.
set -euo pipefail
repo=$(git -C "$(dirname "$0")/.." rev-parse --show-toplevel)
sha=$(git -C "$repo" rev-parse --verify "${1:-HEAD}^{commit}")
root="$HOME/storage/ants-viewer"
rel="$root/releases/${sha:0:12}"
mkdir -p "$root/releases"
if [ ! -f "$rel/.published" ]; then
  rm -rf "$rel.tmp" && mkdir -p "$rel.tmp"
  git -C "$repo" archive "$sha" src resources deps.edn worker.edn board-live.edn board-view.edn a1-page.edn \
    | tar -x -C "$rel.tmp"
  # The worker alias reads the engine from ../futon2/generic in a checkout.
  # A release has no sibling checkout: use the pin that the v2 alias names.
  python3 - "$rel.tmp/deps.edn" <<'PY'
import re, sys
p = sys.argv[1]; s = open(p).read()
pin = re.search(r':git/sha "([0-9a-f]{40})"', s).group(1)
local = 'futon2/generic {:local/root "../futon2/generic"}'
git = ('futon2/generic {:git/url "https://github.com/tothedarktowercame/futon2.git" '
       ':git/sha "%s" :deps/root "generic"}' % pin)
start = s.index(':worker {')
end = s.index(':main-opts', start)
block = s[start:end]
if local not in block:
    sys.exit("publish: the :worker alias no longer names ../futon2/generic; update this script")
open(p, 'w').write(s[:start] + block.replace(local, git) + s[end:])
print("engine pin", pin)
PY
  (cd "$rel.tmp" \
     && clojure -J-XX:ActiveProcessorCount=2 -M:worker-build \
     && clojure -J-XX:ActiveProcessorCount=2 -M:worker-build:board-live \
     && clojure -J-XX:ActiveProcessorCount=2 -M:a1-page)
  test -s "$rel.tmp/target/worker/worker.js" && test -s "$rel.tmp/target/worker/board.js" \
    && test -s "$rel.tmp/target/worker/a1.js"
  rm -rf "$rel.tmp/target/worker/compiled" "$rel.tmp/target/worker/board-compiled" "$rel.tmp/target/worker/a1-compiled"
  echo "$sha" > "$rel.tmp/.published"
  rm -rf "$rel" && mv "$rel.tmp" "$rel"
fi
ln -sfn "$rel" "$root/current"
systemctl --user restart ants-worker-view
echo "published $sha at $rel"
# keep the three newest releases
ls -1dt "$root"/releases/*/ | tail -n +4 | xargs -r rm -rf
