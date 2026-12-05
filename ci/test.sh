#!/usr/bin/env bash
# This app's own tests. check.yml runs this after the packages are installed;
# run it yourself with `bash ci/test.sh` before you push.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

# The GitHub Pages cover keeps its title, language and single Atlas link.
node scripts/check_cover.mjs

# The browser smokes in refresh-data.yml install Playwright from the lockfile;
# package.json and package-lock.json must agree on the pinned version.
test "$(jq -r '.devDependencies.playwright' package.json)" = "1.55.1"
test "$(jq -r '.packages["node_modules/playwright"].version' package-lock.json)" = "1.55.1"
echo "playwright pin ok: 1.55.1"

# Every R test under tests/: unit conversion and censoring maths, the bundle
# and refresh-candidate contracts, the runtime file list, the reviewed Connect
# package lock, and the browser message handlers. All of them run, then the
# step fails if any one did.
failed=0
for t in tests/*.R; do
  if Rscript --vanilla "$t"; then
    echo "PASS $t"
  else
    echo "::error file=$t::test failed"
    failed=1
  fi
done
exit "$failed"
