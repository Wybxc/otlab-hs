#!/bin/sh
set -eu
ghc_cmd=$1
dest=$2
mkdir -p "$dest"
# Do not accept a missing package, a parse error or a failed build as success.
"$ghc_cmd" -v0 -XGHC2021 -isrc -fno-code src/OTLab.hs
for file in test/reject/*.hs; do
  log="$dest/$(basename "$file").log"
  if "$ghc_cmd" -v0 -XGHC2021 -isrc -fno-code "$file" >"$log" 2>&1; then
    echo "Unexpected typecheck success in $file"
    exit 1
  fi
  if ! grep -q "Couldn't match type" "$log"; then
    cat "$log"
    exit 1
  fi
  echo "Rejected as expected: $file"
done
