#!/usr/bin/env bash
# This app's own tests. check.yml runs this after the packages are installed;
# run it yourself with `bash ci/test.sh` before you push.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

# The GitHub Pages cover keeps its title, language and single Atlas link.
node scripts/check_cover.mjs

# The browser smoke below installs Playwright from the lockfile; package.json
# and package-lock.json must agree on the pinned version.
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

# The shared climate layer's release check, after its test: the layer, the
# stated driver table and the aquatic weather file are present, of the same
# release, and listed in manifest.json, so the driver card shows on Connect.
# shellcheck disable=SC2016 # the single-quoted program is R, not shell
if Rscript --vanilla -e 'source("R/climate.R"); climate_ci_check("data", "aquatic", c("swc_spc", "swc_doc"))'; then
  echo "PASS the climate layer release check"
else
  echo "::error::the climate layer release check failed: copy R/climate.R, data/driver_priors.csv and data/climate_aquatic.rds from one release and regenerate manifest.json"
  failed=1
fi

# The committed search index and codebook are what scripts/build_search_index.R
# makes from the committed bundle. Rebuild them and compare the content: the
# index as R objects (all.equal, because a mean can differ in its last bits
# between machines), the codebook as text. The committed files are put back.
derived_tmp=$(mktemp -d)
cp data/search_index.rds data/codebook.csv "$derived_tmp/"
restore_derived() {
  cp "$derived_tmp/search_index.rds" data/search_index.rds
  cp "$derived_tmp/codebook.csv" data/codebook.csv
}
trap restore_derived EXIT
# shellcheck disable=SC2016 # the single-quoted program is R, not shell
if Rscript --vanilla scripts/build_search_index.R >/dev/null &&
   COMMITTED_DIR="$derived_tmp" Rscript --vanilla -e '
     d <- Sys.getenv("COMMITTED_DIR")
     same_index <- isTRUE(all.equal(readRDS(file.path(d, "search_index.rds")),
                                    readRDS("data/search_index.rds")))
     same_codebook <- identical(readLines(file.path(d, "codebook.csv"), warn = FALSE),
                                readLines("data/codebook.csv", warn = FALSE))
     if (!same_index) message("data/search_index.rds differs from a rebuild.")
     if (!same_codebook) message("data/codebook.csv differs from a rebuild.")
     quit(status = if (same_index && same_codebook) 0L else 1L)'; then
  echo "PASS derived files: the search index and codebook match a rebuild"
else
  echo "::error::data/search_index.rds or data/codebook.csv differs from a rebuild: run Rscript --vanilla scripts/build_search_index.R and commit both"
  failed=1
fi
restore_derived
trap - EXIT
rm -rf "$derived_tmp"

# The refresh candidate verifier on the committed files. It recomputes the
# search index and codebook on its own and refuses a bundle that loses sites,
# analytes or rows against the previous commit's bundle (on a pull request,
# the base branch). It must also refuse a misspelt flag and an extra argument.
if Rscript --vanilla scripts/verify_refresh_candidate.R data/neon_swc.rds --require-current-unit-contarct 2>/dev/null; then
  echo "::error::the refresh verifier accepted an unknown flag"
  failed=1
elif Rscript --vanilla scripts/verify_refresh_candidate.R data/neon_swc.rds extra-positional 2>/dev/null; then
  echo "::error::the refresh verifier accepted an extra positional argument"
  failed=1
else
  echo "PASS the refresh verifier refuses an unknown flag and an extra argument"
fi
# Its search-index comparison is exact, and the committed index is built on
# Linux; on macOS a mean differs in its last bits, so it runs on Linux only.
if [[ "$(uname -s)" == "Linux" ]]; then
  baseline=$(mktemp)
  if git cat-file -e "HEAD^1:data/neon_swc.rds" 2>/dev/null; then
    git show "HEAD^1:data/neon_swc.rds" >"$baseline"
    echo "Verifier baseline: data/neon_swc.rds at $(git rev-parse --short HEAD^1)"
  else
    cp data/neon_swc.rds "$baseline"
    echo "Verifier baseline: no parent commit here, so the committed bundle itself"
  fi
  if Rscript --vanilla scripts/verify_refresh_candidate.R "$baseline"; then
    echo "PASS the refresh verifier accepts the committed files"
  else
    echo "::error::scripts/verify_refresh_candidate.R refused the committed files"
    failed=1
  fi
  rm -f "$baseline"
else
  echo "SKIP the refresh verifier: its exact search-index comparison needs Linux; check runs it"
fi

# Start exactly the files manifest.json lists, the way Connect does, and drive
# the app in Chromium: a deep link, three tabs, a site change through the map.
# In CI the installed package versions must also equal manifest.json's.
if [[ "$(jq -r '.version // empty' node_modules/playwright/package.json 2>/dev/null)" != "1.55.1" ]]; then
  npm ci --ignore-scripts --no-audit --no-fund
fi
exact_arg=""
if [[ "${GITHUB_ACTIONS:-}" == "true" ]]; then
  ./node_modules/.bin/playwright install --with-deps chromium
  exact_arg="--require-exact-packages"
else
  ./node_modules/.bin/playwright install chromium
  # The smoke gives the app its own HOME, which hides a library found through
  # HOME (the usual place on a desktop); name this session's libraries.
  R_LIBS="$(Rscript --vanilla -e 'cat(setdiff(.libPaths(), .Library), sep = ":")')"
  export R_LIBS
fi
if WATER_CONNECT_SMOKE_PORT="${WATER_CONNECT_SMOKE_PORT:-${BOOT_PORT:-3939}}" \
   bash scripts/connect_runtime_smoke.sh ${exact_arg:+"$exact_arg"} --browser; then
  echo "PASS the Connect runtime cold start and browser smoke"
else
  echo "::error::the Connect runtime cold start or its browser smoke failed"
  failed=1
fi

exit "$failed"
