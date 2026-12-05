#!/usr/bin/env bash
# After a push to the watched branch, wait until Connect serves this commit.
# The app prints the MD5 checksums of its runtime files in a
# <meta name="ddl-runtime-receipt"> tag; the receipt below is built from the
# same checksums in manifest.json, so a pass means this commit is what is live.
# Then a real browser drives one Shiny session on the published app.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
SMOKE_APP_RECEIPT=$(jq -r '[.files | to_entries | sort_by(.key)[] | .value.checksum] | join(".")' manifest.json)
test -n "$SMOKE_APP_RECEIPT"
export SMOKE_APP_RECEIPT
export SMOKE_MAX_ATTEMPTS="${SMOKE_MAX_ATTEMPTS:-9}"
export SMOKE_SLEEP_BASE="${SMOKE_SLEEP_BASE:-20}"
export SMOKE_CONNECT_TIMEOUT="${SMOKE_CONNECT_TIMEOUT:-10}"
export SMOKE_MAX_TIME="${SMOKE_MAX_TIME:-30}"
sleep "${LIVE_FIRST_WAIT:-45}"
bash scripts/post_deploy_smoke.sh \
  "Connect Cloud app=$CONNECT_URL" \
  "GitHub Pages landing=$COVER_URL"

npm ci --ignore-scripts --no-audit --no-fund
./node_modules/.bin/playwright install --with-deps chromium
node scripts/browser_smoke.mjs "$CONNECT_URL"
