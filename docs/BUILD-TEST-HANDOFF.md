# Build, test, and handoff record

## 2026-12-15 MST - the shared climate layer of 2026-12-15

- Branch `fix/stat-line-breaks` from `main` `ca7b65e`, a draft pull request;
  a bounded worker for the lead, following
  `neon-polish-2026-12/BATCH-2026-12-15-BRIEF.md`.
- `R/climate.R` (`846fe21e`) and `tests/test_climate.R` (`7d518b0a`) copied
  byte for byte from `LAYER-2026-12-15`. `climate_nbsp()` now also binds <,
  >, and the two or-equal signs beside r and p, typed or as HTML names. No
  card line changes: the old and new `climate_nbsp()` give the same text for
  all 126 card lines the layer test builds.
- Nothing new is wrapped. The card lines, the detail's "in context" sentence
  and its setting line already pass through `climate_nbsp()` (2026-12-06), and
  no string the app writes holds an r or a p with a spaced sign. The
  Relationship tab's "p-value (slope): ..." is a label and a value, a form
  `climate_nbsp()` does not bind; the regression's r squared and p print in a
  chart subtitle and in the PDF, which stay as they are.
- Measured (this Mac, Playwright 1.62.1 Chromium, mobile viewport with touch,
  no NEON token, outside requests refused; `main` from `git archive`): SYCA,
  MAYF and COMO at 320, 375 and 390 px; the Seasonal pattern card for each
  yearly measurement on its switch, its detail, and the Relationship tab's
  fit statistics. On `main` and here alike: 33 r or p statistics read, 0
  split, each one bound by a no-break space; "p-value (slope)" read 9 times,
  0 split. The statistic text is the same; no console or page errors.
- `manifest.json`: one checksum (`R/climate.R`) by `node ci/manifest.mjs fix`,
  13 files. The runtime receipt is worked out from them at start, so nothing
  else changes.
- `BOOT_PORT=8420 bash ci/local.sh` passed (2 min 28 s): every test under
  `tests/` (86 climate checks, 5 skipped), the climate release check, the
  Connect runtime cold start and browser smoke, boot ok, "phone ok:
  ?site=SYCA, then ARIK through the picker, at 390 px", manifest 13 files.
  The refresh verifier's exact index comparison runs on Linux only (CI).
- Not verified: WebKit, Firefox, a real phone, other widths, text Plotly
  draws as SVG, the deployed app, the refresh workflow (not dispatched).
- Next action: green CI on the draft pull request, then a person merges when
  no refresh run is in progress.

## 2026-12-09 MST - dialog focus returns to the opener, and the page scrolls after a dialog chain

- `www/dialog-focus.js`, the shared suite block (version 4, byte copy, md5
  `8f62d373fa194fc91c31a124a2ef33ed`), loaded in `app.R` right after
  `pincards.js` with `wc_asset()`. It joins `WATER_RUNTIME_FILES`,
  `scripts/runtime_manifest_files.R` and `APP_FILES`: 13 published files, so
  the runtime receipt changes. The phone session checks it through
  `DIALOG_OPENERS` in `ci/app.conf`; `scripts/browser_smoke.mjs` checks the
  one dialog chain (About this site, then How this site was sampled).
  **Next action:** after the merge, TG-Data-Apps `.claude/neon/suite.json`
  needs `www/dialog-focus.js` in water-chem's receipt files, or the suite
  probe reports live != HEAD on a live app that matches.

## 2026-12-06 MST - the shared climate layer 2026-12-4, statistics kept on one line, and the CI guard

- Branch `layer/2026-12-4` from `main` `c5e8361`, a draft pull request; a
  bounded worker for the lead. The entries below stay as written.
- The five layer files copied byte for byte from the 2026-12-4 release:
  `R/climate.R` (`e30e92d5`), `data/driver_priors.csv` (`97cccfda`),
  `data/climate_aquatic.rds` (`63df4bb4`), `data/aquatic_settings.csv`
  (`83f47d26`) and `tests/test_climate.R` (`14b198e3`; 85 checks pass, 5 skip
  in an app copy). `climate_ci_check()` passes. The release is wording only:
  no card changes tier and no number moves. What a reader sees change here:
  the conductance reason under "Why this driver" at MART, MCRA, BIGC, TECR,
  REDB and SYCA, and SYCA's "What it waits for", now "NEON discharge and
  flood dates." No card line changes.
- `tests/test_climate_card.R` pinned SYCA's old wait ("2022 reach move"),
  which the release takes out of the desert stream row. It now pins the new
  wait; with the 2026-12-3 files it fails at that check. The reach move is
  still in the detail's list of water years left out, which the test checks
  as before.
- `climate_nbsp()` on the page text: the five card lines (`app.R:2526-2530`),
  the detail's "in context" sentence (`:2596`), and the detail's setting line
  and the text after it (`:2625`). Not the "Why this driver" line or a wait.
  No statistic of the app's own is wrapped: the regression's r squared and p
  print in a chart subtitle, and its HTML line reads "p-value (slope):".
  `tests/test_climate_nbsp.R` reads `app.R`'s parse tree; it fails on `main`
  (the setting line first) and on six altered copies (one line unwrapped,
  the "in context" sentence, the detail's setting line, the text after it,
  and a wrapped "Why this driver" line).
- Measured (Playwright Chromium, the app with no NEON token and every outside
  request refused), MAYF and COMO on the Seasonal pattern tab, the card and
  the detail: at 375 and 1440 px, 7 statistics on 5 lines; 0 broke on `main`
  and 0 here. A sweep of the card from 320 to 430 px, one px at a time: on
  `main` MAYF broke at 25 widths (42 breaks) and COMO at 53 (53 breaks); here
  0 and 0. Every statistic here holds a no-break space (14 of 14). No console
  errors.
- CI template from TG-Data-Apps `990deec`: `ci/parse.R` runs
  `ci/setter-priority.R` ("setters ok: 38 observers in 4 R files"), and
  `ci/local.sh` runs `ci/phone.mjs` after `boot.sh`. `ci/app.conf` sets
  `PHONE_SITES="SYCA ARIK"`, `PHONE_PICKER="map #map"` and
  `PHONE_BAND="#context_band"`. `ci/setter-priority.allow` is empty. The 15
  shared files equal the template byte for byte.
- `manifest.json`: four checksums (`app.R`, `R/climate.R`,
  `data/climate_aquatic.rds`, `data/driver_priors.csv`) by
  `node ci/manifest.mjs fix`. The runtime receipt is worked out at start from
  the twelve files, so nothing else changes; `data/aquatic_settings.csv` stays
  off the runtime list.
- `BOOT_PORT=7831 bash ci/local.sh` passed: "phone ok: ?site=SYCA, then ARIK
  through the picker, at 390 px; the band named ARIK 308 ms after Explore".
  With `NODE_PATH=/nonexistent` it passed too, but the phone session still
  ran: `ci/test.sh` installs Playwright 1.55.1 into this repo's
  `node_modules`, and `ci/phone.mjs` finds it there. From a copy without
  `node_modules` it skips with one line.
- Left as they are: the version mentions in `DEPLOY.md`, `README.md`,
  `docs/DRIVER-KNOWLEDGE-PACKAGE.md` and `docs/project-status.md`.
- Commands and environment: macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0),
  Node 24.20.0, Playwright 1.62.1 for the measurement.
- Next action: green CI on the draft pull request, then a person merges when
  no refresh run is in progress, and checks that the live app serves the new
  commit with the driver card showing.

## 2026-12-06 MST - the climate card's response is set before the outputs

- Branch `fix/setter-priority` from `main` `0adbb69`, a draft pull request; a
  bounded worker for the lead. No refresh run in progress when pushed.
- `observeEvent(list(input$site, main_a()), ...)`, which sets `drv_resp()` for a
  new site or main analyte, runs at priority 100, as `dates_owner` and
  `narrow_now` do since the entry below. `drv_card` and `drv_scatter` read
  `drv_resp()` beside `input$site`, so at priority 0 they could run first and
  be invalidated again in the same flush: the shape that made Shiny's client
  refuse a whole flush on a phone. No session fails on `main`; the lead's static
  scan of every observer found this one setter of that shape left at priority 0
  (and none after this change).
- Check: `tests/test_tab_after_load.R` adds this observer to its priority loop.
  It fails on `main` `0adbb69` ("must run before the outputs (priority above
  0)").
- Measured, the app run with no NEON token and every non-local request refused:
  - Phone probe, six sessions (four at 390 px, two at 1440 px; a picker load
    or a cold `?site=SYCA`, then a switch to ARIK), on `0adbb69` and here: 6 of
    6 sessions pass both times, 12 of 12 loads name the site, 0 console errors
    at 390 and 1440 px, 0 refused flushes, 0 flushes with an output run twice.
  - Seasonal pattern tab, site SYCA to ARIK, at 1440 and 390 px: `drv_card`
    and `drv_switch` run once each, in one flush, on `0adbb69` and here. The
    priority removes the order dependence; no double run was seen before it.
    A main analyte change from field to lab specific conductance keeps the same
    response and reruns neither, on both. `drv_scatter` sits in the detail
    dialog and was not opened.
- Commands and environment: macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib
  0.12.0), Node 24.20.0, Playwright 1.62.1 (Chromium 151). `BOOT_PORT=7491
  bash ci/local.sh` PASS (static and parse, climate 80 passed and 4 skipped,
  the ready-hold guard with the setters before the outputs, the Connect cold
  boot and browser smoke, boot ok, manifest 12 files match).
- Next action: green CI on the draft pull request, then a person merges when no
  refresh run is in progress.

## 2026-12-06 MST - ready waits for the band, focus moves to it, and a phone keeps every flush

- Branch `fix/ready-and-focus` from `main` `2d470dd`, a draft pull request.
  Four follow-ups to the tab fix below, and one bug they turned up.
- Search "Go to site": the button raised the working veil, and the idle Shiny
  sends just before the flush with the switch to Overview cleared it, so a tab
  chosen then was switched back (0 of 5 kept on `main`, 5 of 5 here).
  `enter_site()` now sends `wcVeilHold` at once, ahead of that idle, and the
  idle listener leaves a held veil alone.
- Ready before the band: on `main` every load said ready before the context
  band named the new site (0 of 15: cold loads had no band yet, the others
  still named the old site; 15 of 15 here). The hold ends only when the reveal
  callback has sent `wcVeilFlushed`, the band names the site (a
  MutationObserver on `#context_band`), and the server has answered a ping
  from `session$onFlushed()`. No timer beyond the existing 30 s safety.
- Focus: when the hold ends, focus goes to `#context_band .context-band`
  (tabindex -1, no scroll): 0 of 14 loads on `main`, 14 of 14 here. The
  uiOutput container `#context_band` has `display: contents` and cannot take
  focus. A person on a visible control outside the splash and the map popup
  keeps their focus (the Compare tab link: kept on both).
- The picker marker that sometimes did not show (the popup's Explore button
  gone): the app, not the probe. `narrow()` was a reactive over `client_w`,
  which the browser sends on every resize, including the kickMaps sends and
  the tab-shown nudge, so the marker observer cleared and redrew the markers
  about 0.8 s and 1.2 s after Change site, closing a popup opened in that
  second. `narrow()` now reads a reactiveVal that changes only when the width
  crosses 700 px. Popup lost in 3 of 10 sessions on `main`, 0 of 10 here (30
  popup switches); a popup opened 300 ms after Change site was closed 2.5 s
  later on `main` at 1440 and 390 px, and stays open here.
- Found on the way, on a phone: the message that brings a new site's date
  window also reports the splash's `map_hint` as hidden. `dates_owner` was set
  after the outputs had run in that flush, so `map_hint` was invalidated again
  while suspended, Shiny sent its earlier value, and Shiny's client refused the
  whole flush ("unexpected state of 'invalidated'"). The band, the summary
  strip, the card caption and the Overview scope stayed on the site just left,
  greyed as recalculating: 4 of 4 first sessions at 390 px on `main` (0 of 2 at
  1440 px). Both reactiveVal setters (`dates_owner`, `narrow_now`) now run at
  priority 100, ahead of the outputs: 4 of 4 first sessions ok, no console
  errors, and a Shiny trace shows `map_hint` run once in that flush. Without
  that change the hold above would have kept the veil up for 30 s on that path.
- Checks: `tests/test_tab_after_load.R` adds parse-tree and veil-script checks
  for the hold, the ping, the focus move, `narrow()` and the two priorities; it
  fails on `main` and on each of 18 mutations. `scripts/check_tab_after_load.mjs`
  now makes a cold, an in-session and a Search load per site and requires the
  tab kept, the band naming the site and focus on the band (or kept on the
  Compare tab link) at ready; the first site runs at 390 px, so run it against
  a freshly started app. `main` 15 of 15 fail, this branch 15 of 15 pass, and
  this branch without the priorities fails the phone's in-session load.
- Measured on this Mac (R 4.5.2, shiny 1.14.0, Playwright 1.62.1 Chromium),
  `main` against this branch: ready comes later, because it now waits for the
  band (cold 0.46 to 0.96 s on `main`, 0.95 to 1.53 s here; in session 0.04 to
  0.09 s, 0.2 to 0.28 s; Search 0.01 to 0.02 s, 0.12 to 0.15 s). Plot outputs
  sent more than once in the 2.5 s after a tab switch: 11 to 5 at 1440 px and
  10 to 4 at 390 px (the rest are the Predictor and Search outputs). Unchanged
  on both: 12 widgets across the 9 tabs, none at 0 width, 7 Plotly charts
  drawn, at 1440 and 390 px; `?site=` kept; 34 picker markers; no console
  errors; the phone scroll to the tabs. `scripts/browser_smoke.mjs` passes
  against the local app.

## 2026-12-06 MST - a tab chosen as a site finishes loading stays chosen

- Branch `fix/ready-after-flush` from `main` `a6429c7`, a draft pull request.
  The suite brief: a tab a person picks just as a site finishes loading was
  switched back to the landing tab.
- Cause here: `enter_site()` showed the tabs at once (shinyjs messages go out
  at once), while `nav_select("main_tabs", tab)` and the site update reach the
  browser with the end of the flush, and Shiny reports idle just before that
  flush. In session (Change site, then Explore from the map popup) the click's
  veil cleared at that idle with the tabs on screen, and a tab chosen then was
  switched back: 0 of 11 kept on `main`.
- Fix: the splash, tabs and splash-guide calls run in
  `session$onFlushed(..., once = TRUE)` after `nav_select()`, and the phone
  scroll to the tabs runs after the reveal. When the tabs were hidden and the
  site is already selected (a deep link to the default site SYCA, or Explore on
  the site just left), the reveal raises the working veil itself and clears it
  after the next flush. On shiny 1.14 the veil already rose on that path,
  because the select binding fires `shiny:inputchanged` on every update even
  when the value does not change; on `main` it rose only after the tabs had
  shown unveiled, with an idle before the switch.
- Checks: `tests/test_tab_after_load.R` reads `enter_site()` from the parse
  tree; it fails on the previous `app.R` and on four broken variants (tabs
  shown before the switch, veil on every load, no nested clear, `once`
  dropped). `scripts/check_tab_after_load.mjs` is a browser check, not a
  runtime file: 5 sites cold plus 5 in-session switches, exit 0 here (10 of 10
  kept) and exit 1 on `main` (5 of 10, every in-session switch, switched back).
- Measured on this Mac (R 4.5.2, shiny 1.14.0, Playwright 1.62.1 Chromium),
  `main` against this branch: cold ARIK, HOPB and CRAM kept 9 of 9 on both;
  cold SYCA read at the first idle with the tabs on screen 0 of 3 on `main`,
  3 of 3 here, where the first such moment is the veil clearing after the
  switch; in session 0 of 11 and 16 of 16; Explore on the site just left
  switched back on `main`, kept here, with no veil left up after 6 s; the
  flagship button and browser Back kept on both. On both: no console errors
  at 1440 and 390 px, `?site=` kept, the picker after a deep link and Change
  site shows 34 markers with loaded tiles (15 at 1440, 4 at 390), the Explore
  popup is closed after a load, and the served page keeps `ddl-app-ready`,
  the runtime receipt, the title and `lang`. `BOOT_PORT=7437 bash ci/local.sh`
  passed.
- Measured and not changed: Search's "Go to site" while the tabs show still
  loses a tab chosen at ready (0 of 3 on both): the click raises the veil and
  the idle before the flush clears it. The veil clears before the context band
  names the site (cold 9 of 9, in session 3 of 3, on both): the band draws in a
  later cycle, after the tabs report that they are visible. Focus stays on the
  page body after a load on both. The probe's third in-session switch once
  found no CRAM marker for 20 s, on `main` (1 of 4 runs) and here (2 of 6); a
  direct run of the same steps found the marker 2 of 2.
- Not verified: the deployed app, Safari and Firefox, a real phone.
- Next: the lead decides on the Search path and on clearing the veil only
  after the band draws; the options are in the pull request.

## 2026-12-05 MST - the shared climate layer 2026-12-3 on the driver card

- Same branch `drivers/2026-12-2` and draft pull request #38. The entry below
  is the 2026-12-2 record and stays as written.
- The five layer files copied byte for byte from the 2026-12-3 release:
  `R/climate.R` (`bb8fc3a7`), `data/driver_priors.csv` (`1d82047d`, 163 rows),
  `data/climate_aquatic.rds` (`6b836831`), `data/aquatic_settings.csv`
  (`4b65e621`) and `tests/test_climate.R` (`bd4ad47a`; 80 checks pass, 4 skip
  in an app copy). `manifest.json`: three checksums, by
  `node ci/manifest.mjs fix`. The feed, its builder and the app code are
  unchanged; `tests/test_annual_signals.R` and `climate_ci_check()` pass as
  before.
- What the release changes on these cards: CUPE and GUIL conductance state no
  driver and wait for NEON discharge and storm dates (the weather record at
  the sampling point does not hold Hurricane Maria: September 2017 reads
  131 mm at CUPE against a 252 mm normal, 4th driest of 35). A no-clear-link
  card says "No clear link yet" and gives the r a record this short would
  need. The pixel caveat shows at nine sites: snow that falls higher in the
  catchment is not counted at BLDE, COMO, MCRA, REDB, TECR and WLOU, and the
  stream drains a far larger area at ARIK, BLUE and SYCA. "peak snow water" is
  lower case mid-sentence, and CARI and OKSR read "Arctic and subarctic
  stream".
- Measured on the committed feed: of the 34 cards a site opens on, 3
  suggestive (KING, MAYF and REDB conductance), 19 no clear link, 1 too few
  (SYCA, 2 of 6 water years so far) and 11 with no stated driver (BARC, BLWA,
  CUPE, FLNT, GUIL, LIRO, PRLA, PRPO, SUGG, TOMB, TOOK). All 43: 4 suggestive,
  26 no clear link, 2 too few and 11 with no stated driver. No card here
  prints the one-year sentence ("Without 2018, r = ...") on the committed
  feed.
- `tests/test_climate_card.R`: the pixel caveat's sites and its two sentences
  come from the layer's constants (`CLIMATE_AQUATIC_PIXEL_CAVEAT_SITES`, the
  snow and basin lists and sentences), not typed here; CUPE and GUIL
  conductance state no driver with the storm-dates wait; no card keeps a
  2026-12-2 sentence. With the 2026-12-2 files in place the new test stops at
  CUPE, and 29 cards carry an old sentence.
- The detail window of a card with no stated driver now says what it waits
  for, in the card's own sentence ("Waiting for NEON discharge and storm
  dates."), below the reason (`drv_none_wait()` in `helpers.R`, the lead's
  decision on this pull request). A site's own lead can stand over its
  setting's no-driver row (CRAM's DOC), so a lead link decides, as on the
  card. The card test checks that each of the 11 no-driver cards gets the
  card's sentence, that the cards with a stated driver get none, and that
  `app.R` prints it.
- Card fit at 390 px (Playwright, 390 by 844, Chromium): the card is 353 px
  wide and 313 to 417 px tall at the six sites below; COMO, with "A record
  this short ..." and the snow caveat, is the tallest. The longest caveat the
  layer can print (opposite, both p values and "Without 2018, r = +0.06."),
  put into REDB's card in the page only, with its snow caveat, makes it 463 px.
  In every case no line is wider than its box, the card body does not scroll
  inside, the footer link stays in the card and the page does not scroll
  sideways. At 1440 px the cards are one line per sentence, 198 to 233 px.
- Looked at in Playwright at 1440 and 390 px: KING, SYCA, COMO (both sides),
  CUPE, ARIK and OKSR, card and detail. No console or page errors; the scatter
  is 750 px wide at 1440 and 324 px at 390.
- Local proof on macOS, R 4.5.2: `BOOT_PORT=7452 bash ci/local.sh` passed.

## 2026-12-05 MST - this site's climate driver on the Seasonal pattern tab

- Branch `drivers/2026-12-2` from `main` @ `1011b72`, which carries #35 and
  #37. Pull request #38 (draft).
- The NEON suite's shared climate layer, version 2026-12-2, copied byte for
  byte: `R/climate.R`, `data/driver_priors.csv`, `data/climate_aquatic.rds`
  (Daymet v4 R1 at each aquatic sampling point, 1991 to 2025),
  `data/aquatic_settings.csv` and `tests/test_climate.R` (56 checks pass, 4
  skip in an app copy). Nothing in them is edited here.
- `scripts/build_annual_signals.R` builds `data/annual_signals.rds`
  (`neon-annual-signals-v1`) from the committed bundle: `swc_spc` and
  `swc_doc`, one value per site and water year (October to September, named by
  the year it ends in), the median of the monthly medians; effort is the months
  sampled. Thin means left out of the test: fewer than three quarters of the
  site's usual months, at least half its months mostly below detection, or an
  earlier design era; the note says which. The values the app gates as
  implausible are left out. 725 rows, 34 sites, water years 2012 to 2026, 137
  thin, 55 of them for an earlier design era. `tests/test_annual_signals.R`
  rebuilds the feed and compares it by content, recomputes every row with
  dplyr (eras taken from `SAMPLING_NOTES`, not the script's table), and checks
  the era table, fixtures and base rates.
- One design era per test (the lead's decision on this pull request). The rule
  is one table, `ANNUAL_SIGNALS_ERAS` in `scripts/annual_signals.R`: SYCA's
  water years through 2022, before the reach move of January 2022 (change log
  60906; 2022 mixes the two reaches and reads "partly"), and water years
  through 2018 at BARC, CRAM, LIRO, PRLA, PRPO and SUGG, while inlet and outlet
  samples were still pooled with the lake's (16402). The change alters both
  yearly numbers at those lakes: the samples behind each sampling day fall
  from about 2.4 to 3.8 before 2018 to 1.0 to 2.1 after, for conductance and
  DOC alike, and not at TOOK, which the change log does not name. A year up to
  the last earlier-era one stays in when none of its samples predates the
  change. The test fails when a documented design, site or method change that
  reaches conductance or DOC has no row.
- The card, below the seasonal chart: the setting line, the driver line, the
  caveat line and, at COMO, MCRA, REDB and TECR, the pixel caveat. Conductance
  at 24 sites, DOC alone at CRAM, and a switch at the nine streams where both
  have a stated driver (BLDE, COMO, HOPB, LECO, LEWI, MAYF, POSE, WALK, WLOU).
  It opens on the analyte on screen when that analyte has a card at the site,
  otherwise on conductance. Of the 34 cards a site opens on: 3 suggestive
  (KING, MAYF and REDB conductance), 21 no clear link, 1 too few (SYCA, 2 of 6
  water years so far) and 9 with no stated driver (BARC, SUGG, LIRO, PRLA,
  PRPO, TOOK, BLWA, FLNT, TOMB). With the DOC side of the switches, 43 cards:
  4 suggestive (LEWI DOC added), 28 no clear link, 2 too few (WALK DOC, 5 of
  6) and the same 9. CRAM's DOC tests 2019 to 2025: 7 water years, r = +0.42,
  p = 0.36, no clear link. The footer link opens the detail: the water years
  against the driver (those left out hollow, labels placed by
  `label_positions()`), the drivers tried with r and corrected p, the water
  years left out with each reason and the noted ones, how the yearly number is
  made, and where the weather comes from.
- Published files: twelve. `app.R` sorts its list by code point
  (`method = "radix"`), the order of the receipt checks' `jq sort_by(.key)`;
  a locale sort puts `R/climate.R` after `data/` and the receipt would never
  match. `manifest.json` regenerated with `node ci/manifest.mjs fix`.
- CI: `tests/test_climate_card.R` builds every card and pins the response the
  card opens on (and the `app.R` wiring that passes the analyte on screen), the
  SYCA and CRAM eras and the detail's list of years left out; `ci/test.sh`
  runs `climate_ci_check("data", "aquatic", c("swc_spc", "swc_doc"))`; the
  browser smoke requires REDB's card on the Seasonal pattern tab.
- Refresh: the producer rebuilds the feed before `write_manifest.R`, the
  validator runs `tests/test_annual_signals.R` (it passes with only that job's
  packages: jsonlite, digest, dplyr, tidyr, tibble), and the publisher carries
  the feed in both archives, both path allowlists, `git diff --quiet` and
  `git add`. The layer files survive a refresh: `refresh_data.R` writes only
  the bundle, the gitignored coverage table and its receipt, the publisher
  commits on top of the source revision, and `verify_refresh_candidate.R`
  already requires every listed runtime file with its manifest checksum.
- Text from the layer is marked UTF-8 before it reaches the page
  (`clim_utf8()`): under `LANG=C`, as in the cold-start smoke, `source()`
  leaves its literals unmarked and htmltools prints the minus sign as bytes.
  The card and feed tests pass under `LANG=C` too.
- Looked at in Playwright at 1440 and 390 px: SYCA, REDB, COMO (both sides),
  CRAM, LEWI (both sides) and PRPO, card and detail. No console or page
  errors, no sideways scroll; the scatter is 750 px wide at 1440 and 324 px
  at 390.
- Local proof on macOS, R 4.5.2: `BOOT_PORT=7452 bash ci/local.sh` passed.
- After the merge: TG-Data-Apps `.claude/neon/suite.json` lists eight receipt
  files for `water-chem`; it needs the twelve, or the suite probe reports
  live != HEAD on a live app that matches. `live`'s browser smoke now also
  needs REDB's card.

## 2026-12-05 MST - the lock and `manifest.json` record what `check` installs

- Branch `deps/lock-suite-versions` on `main` @ `dad0ead`, which carries #34 and
  the December data (#36). Pull request #37.
- One package set. `config/connect-manifest-packages-v1.json` and
  `manifest.json` hold the 103 records `check` installs from `ci/packages.txt`
  and the 2026-07-15 snapshot. 35 versions moved: the 34 that `check` already
  installed differently (shiny 1.13.0 to 1.14.0, rlang 1.1.7 to 1.3.0, sf 1.0-24
  to 1.1-1 and 31 more) and bslib 0.10.0 to 0.11.0, whose pin is gone from
  `ci/packages.txt` and from the producer's list in `refresh-data.yml`. The
  package names did not change. `terra` stays at 1.8-50; `neonUtilities` and
  `arrow` stay out. The cache key is `water-refresh-geo-closure-v4` in both
  places.
- The lock is kept. The refresh validator compares a candidate's package
  records with it in a job that installs no app packages, and
  `connect_cold_start` derives its `name@version` list from it; both read the
  new lock unchanged.
- `ci/test.sh` passes `--require-exact-packages` in CI again.
- `scripts/write_manifest.R` copies the lock by default, as before. With
  `MANIFEST_PACKAGES=installed`, which `ci/app.conf` sets for the ci/ scripts,
  it records the packages the run installed in the lock's record form, so
  `ci/manifest.sh` compares the committed manifest with a real install.
  `--relock` copies `manifest.json`'s records into the lock. `DEPLOY.md`,
  "Changing a package", has the steps.
- The records come from check run 47532385006 on the first commit. That run
  failed as intended in "Run the app's tests" and "Check manifest.json" and
  uploaded the manifest it built. The old records had been captured on Windows,
  and the terra record carried a later release's description with the version
  field set to 1.8-50.
- The lock's three readers (`scripts/write_manifest.R`,
  `scripts/verify_refresh_candidate.R`, `tests/test_connect_package_lock.R`)
  accept any 40-character `source_commit` in place of one fixed id. The count of
  103 and terra 1.8-50 are still checked.
- Layout, the old lock library against the new set on the same files and the
  December data, every tab plus first load, About and dark mode at 1440 px and
  375 px: card headers have 4 px of vertical padding in place of 8 px; the tabs
  sit 4 px higher and tab content 8 px higher; input labels sit 6 px closer to
  their inputs; pages are 6 to 34 px shorter; the full table under "Show all
  analytes" renders when it is opened. Widths, fonts, colours, charts, the map
  and tables are unchanged. No page or console errors and no sideways scroll.
  The images are on the branch `evidence/lock-suite-versions`.
- Local proof on macOS, R 4.5.2: `BOOT_PORT=7493 bash ci/local.sh` passed.
- After the merge: watch `live`, and that Connect compiles sf 1.1-1 on its
  jammy image as it does for the eight sibling apps.

## 2026-12-04 MST - `refresh-data.yml` no longer runs on pull requests

- Branch `ci/refresh-no-pr`, rebased on `main` @ `7a2a2b9`, which already
  carries the template sync of `check.yml` and `ci/README.md` (#33).
  `refresh-data.yml` lost its
  `pull_request` trigger, the two steps that compared committed
  `data/search_index.rds`, `data/codebook.csv` and `manifest.json` with a
  rebuild byte for byte, and every expression's pull-request branch. The
  scheduled and dispatched paths are unchanged.
- What the pull-request run checked that `check` did not now runs in
  `ci/test.sh`: a rebuild of the search index and codebook compared by
  content (`all.equal` on the index, text on the codebook);
  `scripts/verify_refresh_candidate.R` against the previous commit's bundle,
  plus its refusal of a misspelt flag and an extra argument (the verifier
  runs on Linux only: on macOS arm64 a mean in the committed index differs in
  its last bits, so its exact comparison fails); and
  `scripts/connect_runtime_smoke.sh --browser` on `check`'s library.
- `--require-exact-packages` stays on the scheduled path only. `check`'s
  library (cache `water-refresh-geo-closure-bslib-0.10.0-v3`) differs from
  the reviewed lock in 34 packages (shiny 1.14.0 against 1.13.0, rlang 1.3.0
  against 1.1.7, sf 1.1-1 against 1.0-24 and 31 more; check run 47476471362).
- Local proof on macOS, R 4.5.2: `BOOT_PORT=7471 bash ci/local.sh` passed.

## 2026-12-04 MST - CI moved to the suite `check` and `live` workflows

- Branch `ci/check-live` from `main` @ `181e811`. `ci.yml` (jobs `static` and
  `r-tests`) and `post-deploy.yml` are replaced by the suite's shared
  `check.yml` (job `check`) and `live.yml` (job `live`); `ci/README.md`
  explains each step. `refresh-data.yml` is unchanged and still runs on pull
  requests.
- `ci/test.sh` keeps the cover check, the Playwright pin check and every
  test in `tests/`. `ci/live.sh` runs the old post-deploy steps: the runtime
  receipt smoke against the Connect app and the cover, then the browser
  smoke. `ci/packages.txt` is the refresh producer's install list, because
  `check` also starts the app and runs `scripts/write_manifest.R`.
- No published file, data file or `manifest.json` changed. Local proof on
  macOS, R 4.5.2: `BOOT_PORT=7477 bash ci/local.sh` passed, and
  `bash ci/manifest.sh` reported 8 files and 103 packages matching.

## 2026-12-04 MST - December polish round / [Claude]

- Started from `main` @ `ff58473` (2026-10-28), which is what Connect serves:
  the live `ddl-runtime-receipt` equals the receipt of `main`'s manifest,
  post-deploy run 40790134504 is green, and the suite probe run from a
  current roster reports "receipt matches HEAD, HEAD ff58473" (2026-12-05).
  The 2026-12-04 "live != HEAD" came from a TG-Data-Apps checkout older than
  TG-Data-Apps #144 (2026-10-27): its `.claude/neon/suite.json` lists six
  receipt files for `water-chem`, without `www/pincards.js` and
  `www/vendor/html-to-image-1.11.11.js`. The deploy is fine.
- Branch `polish/2026-12-cleanup`, draft PR #31 against `main`. Tested on macOS
  with R 4.5.2: the local app on 127.0.0.1:7418 and a headless Chromium walk
  at 1440x900 and 375x812 (first load, welcome note, splash, flagship button,
  every tab at SYCA, About, dark mode, the Adjusted p toggle, all six Data
  downloads, then LIRO and ARIK through Change site with every tab). Each
  step checks page and console errors, zero-width widgets, "hit a snag"
  outputs, horizontal overflow, visible em dashes, stray punctuation, and
  plotly labels that leave the figure or overlap.
- Found and fixed, one commit each: Predictor and Search errored ("This view
  hit a snag") until their inputs bound, which the phone walk hit from LIRO
  on; the CI parse step parsed 2 of 36 tracked R files (an unquoted glob);
  chart titles, axis titles and analyte names ran off their cards on a phone
  and in the half-width climatology card; the sticky context band covered a
  third of a phone screen; the welcome note came back on every visit unless
  Start was pressed; Search opened on a conductance threshold that matched 1
  of 34 sites; the Data table printed replicate means to 15 digits; the
  correlation key said "above 25%" where the rule is 25% or more; one visible
  em dash (the Esri attribution); and the refresh workflow's pull-request
  lanes shared the publisher's concurrency group, so a PR push could cancel a
  week-1 scheduled run waiting its turn (GitHub keeps one pending run per
  group).
- Caught by the final `--browser` smoke, which runs the app under LANG=C: the
  new label wrapping crashed the REDB Seasonal pattern chart there ("'split'
  string 1 is invalid UTF-8", a " · " typed in `helpers.R` is unmarked while a
  title built in `app.R` is marked UTF-8). `wrap_plotly_label()` now works in
  UTF-8 in any locale, and `tests/test_plotly_label_wrap.R` checks it in a
  child R under LC_ALL=C (it fails on the old helper). The local walks ran in
  the Mac's default locale and the live app runs in a UTF-8 one (it draws
  "µS/cm"), so neither showed it. Under LANG=C, `main` and this branch both
  draw "<c2><b5>S/cm" in desktop axis titles (`source("helpers.R")` reads the
  file in the native encoding); that is the smoke's locale, not production's.
- Removed, each grepped across the repo first (the commit bodies list the
  proof): `.navbar` CSS and keyframes (`page_fillable()` renders no navbar),
  `mascotCheer()`, `.load-spin`, `output$map_footer` (no `uiOutput` for it),
  and three helpers nothing calls (`canon_unit_of()`, `analyte_indicator()`,
  `add_method_change_marker()`); the tracked `.vs/` files, one of which holds
  a local Windows path; six 2021 README PNGs referenced nowhere. The four 2021
  JPEGs moved beside `legacy/AppReadme.Rmd`, the only file that links them.
- No statistic, estimator, QC rule, data schema or bundle changed.
  `manifest.json` was regenerated with `scripts/write_manifest.R` each time a
  runtime file changed; only the `app.R` and `helpers.R` checksums moved, and
  terra stays at 1.8-50 with `neonUtilities` absent.
- README rewritten on the Small Mammal model: a six-step walkthrough and
  twelve 2x screenshots in `assets/` (98 to 231 KB each), every headline
  number with its definition and caveat, the data, local commands, refresh
  and deploy, layout and the suite. `DEPLOY.md` now names the eight runtime
  files (it said six).
- Gates on the branch head: R parse (37 files), the 15 tests in `tests/`,
  actionlint, shellcheck, `node scripts/check_cover.mjs`, `node --check` on
  the scripts, the Playwright pin, `git diff --check`, the README's
  cold-boot smoke on port 7418 and the same smoke with `--browser` all pass.
  The suite lint shows one red, L16 (`docs/neonize-playbook.md` missing), on
  `main` as well; PR #24 adds the stub.
- Refresh loop: working as designed. Scheduled run 42376648119 (2026-11-07,
  week 1) built, validated and published `1c56a94` to
  `automation/water-chemistry-data-refresh` and opened #30; the runs of 11-14,
  11-21 and 11-28 skipped at the calendar gate. Against `main` the candidate
  adds 768 rows, all PROVISIONAL (707 collected on or before the old
  data-through date, so late arrivals), removes none, moves data through from
  2026-10-07 to 2026-10-21, and revises 11 provisional replicate means where
  late replicates arrived (CRAM 2026-08-03 Cl, F, SO4; MAYF 2026-08-04 Ca, Fe,
  K, Mg, Mn, Na, Si; TOOK 2026-09-07 DOC); `n_reps` changed on 12 rows and no
  RELEASE-2026 value changed. The unit-label rewrite counts are unchanged;
  only the target-label source counts grew. No PR was opened for it, so it
  never had exact-head checks.
- Refresh loop break found on this PR (run 47459299802): `build_candidate`
  failed in `scripts/write_manifest.R` with "Runtime dependency-name drift
  ... Added: watcher". `setup-r` lists a moving CRAN mirror beside the dated
  snapshot in `RSPM`, and its package cache had expired, so pak took the
  newest shiny from the mirror: 1.14.0 on 2026-11-07 (103 names, passed) and
  1.15.0 now, which imports `watcher`. The app's direct package references
  are the same 22 as `main`'s. Fixed with the suite's approved change (as in
  Small Mammal #102 and Ground Beetle #29): every `setup-r` step now sets
  `cran:` to the same dated snapshot, and every dependency cache key is
  rolled. No package is pinned for it. `main` still has the moving mirror, so
  the 2026-12-05 scheduled build fails the same way unless this reaches
  `main` before 13:17 UTC; otherwise a person dispatches a full refresh
  (`skip_download` false) once it is on `main`.
- Review-branch verdict: rebuild first. The next full refresh with the fix
  replaces the candidate; open that branch's PR, let its checks run, then
  merge. A `git merge-tree` of this branch with `1c56a94` had no conflicts and
  all eight manifest checksums matched the merged files, so the two PRs merge
  in either order. Keep #30 open: `post-deploy.yml` closes it once `main`
  contains the branch.
- Release pin "none" is intended (the deferral in `docs/project-status.md`).
- Not changed, reported for brooke: (1) NEON change log 116804 (issue #29)
  says Br, Cl and F run higher and more variable at most sites from
  2017-11-02 to 2023-10-17; 11,994 of the bundle's 20,587 Br, Cl and F rows
  (58%) fall in that window, and pooled medians before, inside and after it
  are F 0.005, 0.050 and 0.053 mg/L, Cl 3.68, 4.02 and 3.23 mg/L, Br 0.005,
  0.005 and 0.016 mg/L (pooled across sites, so only a first look); it needs a
  disposition in `config/neon-product-watch.json`. (2) 15 specific
  conductance values under 5% of their site median pass the 0.5 µS/cm floor
  (12 field, 3 lab), for example ARIK field 0.60 (2016-09-06) and 3.20
  (2024-07-09) against a site median of 504.5.
- Nothing was merged, dispatched or deployed. **Next action:** land the
  snapshot-only `cran:` change on `main` (this PR, or that one commit on its
  own) before the 2026-12-05 13:17 UTC run, or dispatch a full refresh after
  it lands; then merge this PR and the refresh PR (either order) and confirm
  the live receipt and the Search, Predictor and phone views.

## 2026-08-05 MST - manifest-producer bslib drift closure / [Codex]

- Started from exact `origin/main` commit
  `9e2946ca5f07f0c81eac790ad10dcef0c9f0f3d9`. The reviewed production
  manifest records `bslib` `0.10.0`, but the refresh candidate job that runs
  `scripts/write_manifest.R` requested versionless `bslib`.
- Pinned that build/runtime-manifest dependency to exact `bslib@0.10.0` and
  rolled its cache namespace to
  `water-refresh-geo-closure-bslib-0.10.0-v2`. The lock-derived
  `connect_cold_start` lane and its content-addressed cache are unchanged.
- The producer, independent validator, restricted publisher, unit policy,
  scientific tests, runtime allowlist, data, and committed manifest are all
  unchanged. This is **SUITE-PLATFORM / NO RUNTIME OR DRIVER BYTE CHANGE**.
- A default-branch audit found four remaining apps with versionless `bslib` in
  jobs that produce a manifest: Breeding Birds (`master` `07c852c2ed56`, CI
  and refresh), Ground Beetles (`main` `1a768b4ae676`, CI and refresh), Small
  Mammals (`main` `86a94bcf5303`, CI, refresh, and manifest regeneration), and
  Vegetation Structure (`main` `d2b7ef08ee24`, CI, refresh, and manifest
  regeneration). Each committed manifest records `bslib` `0.11.0`.
- The same audit found no versionless `bslib` manifest producer in Driver,
  My Little Inverts, Mosquito Pulse, Plant Diversity, or Plant Phenology;
  those lanes already use an exact version or retained source URL.
- Ruby safe-loaded both workflow files. Static assertions confirmed the single
  Water `bslib@0.10.0` pin, rolled cache, retained manifest writer, unchanged
  runtime/science/config paths, and committed manifest version `0.10.0`.
  `git diff --check` also passed.
- Nothing was pushed, merged, refreshed, or deployed. **Next action:** review
  and publish this exact workflow/docs patch, then close the four reported
  suite findings in app-specific patches before their next manifest build.

## 2026-08-04 EDT - Driver knowledge-package closeout / [Codex]

- Added `docs/DRIVER-KNOWLEDGE-PACKAGE.md` and bound it to NEON product
  `DP1.20093.001`, reviewed source `e2ea753`, independently validated candidate
  `27512485`, PR #15 exact-head workflow 30876917859, production merge
  `ee95af3`, Pages workflow 30878152320, and production check 30878153073.
- Direct inspection of the promoted bundle confirms 200,953 canonical
  observations, 34 analytes, 34 aquatic sites, 2012-01-31 through 2026-07-15,
  and `partial = FALSE`. Unit policy v4 records 14,422 approved missing-label
  rewrites, 75 audited source-row exclusions, and zero numeric-value changes.
- The canonical bundle has 387 distinct aquatic `site × calendar year` rows;
  every site has at least six years (observed range 9–15). The suite audit finds
  zero exact Water-to-terrestrial-Driver site-code joins. Its weaker
  `domain × calendar year` proxy covers 351/387 rows and is explicitly recorded
  as a proxy diagnostic, **not** an eligible join or support claim.
- Formal ecological disposition: **CONTEXT / HOLD DRIVER INGESTION / NO DRIVER
  BYTE CHANGE**. Water chemistry is condition/context, not flow, a producer
  rung, or a causal trophic vote. Integration remains **UNMEASURED** pending
  registered aquatic keys/role, a reviewed adapter, and parity evidence.
- Separate contract disposition: **ADOPT** the audited-unit identity, signed
  replay, deterministic quarantine, and exact-runtime receipt patterns; that
  process decision does not promote an ecological signal.
- Scope is documentation-only: no runtime, data, manifest, workflow, or
  production bytes changed. Static documentation checks and `git diff --check`
  pass on the two-file patch.
- **Next action:** Register this exact package in the Driver suite synthesis and
  keep Water ingestion on HOLD until the aquatic key/role/adapter/parity gate is
  satisfied.

## 2026-08-03 EDT - signed refresh replay and unit policy v4 / Codex

- Full-fetch diagnostic run
  [30852990426](https://github.com/tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App/actions/runs/30852990426)
  ran at exact source `60aca33c36ced33e6f381ee58a551e379acdaf26`.
  It passed the gate and six-file Connect cold start, downloaded the complete
  public product, then failed closed before candidate publication on 25
  previously unaudited unit identities. Production remained on the verified
  196,856-observation baseline.
- The retained artifact contained exactly the three canonical replay files, the
  deterministic unit review, and its receipt. Independent rehash/replay matched
  receipt SHA-256
  `0f533784f24408a938324bfb0b521e11f1b023ee59527ab1c15e0f6318c8102c`
  and review SHA-256
  `c18b00c39f74dae90ae7253dd2371482362b5ce354169826c50dda4281202485`.
  It covers 238,488 lab rows, 8,599 field rows, and the canonical 34-site
  coordinate roster.
- The replay exposed 73 non-target unit identities / 75 source rows in total.
  Forty-eight were already audited. The 25 new identities / 26 rows belong only
  to the two existing anomaly families: 17 WALK-2019 concentration-label
  identities from Florida International University and eight EcoCore_CSU
  TPC/TPN `milligram` identities. The latter remain unresolved legacy
  particulate-unit anomalies because the fetch lacks the defensible
  sample-volume evidence required for a mass-to-concentration conversion.
- Unit policy v4 adds only those exact site/date/analyte/source-label identities
  with their observed source-row counts as upper bounds. It still quarantines
  every mismatch, changes zero numeric values, and fails on a new identity,
  count increase, missing or inexact required laboratory provenance, unknown
  analyte, or unsupported missing-label repair. The six WALK concentration
  families require exact `Florida International University` provenance;
  TPC/TPN exclusions and all 12 registered missing-label rewrites require exact
  `EcoCore_CSU` provenance. Target-label support remains global and may come
  from another laboratory. Replaying the signed source under v4 yields 73 audited
  exclusions, 11,681 approved missing-label identities, and zero unapproved
  identities.
- The review receipt alone is not treated as scientific authority. Validation
  canonicalizes the stored replay, recomputes the deterministic review, and
  requires exact parsed-table and CSV-byte equality with the stored review.
  Full-fetch candidate validation also rebuilds the bundle from that replay and
  requires exact object equality after normalizing only the producer timestamp.
  These strengthened gates still require a fresh exact-head workflow result.
- Release boundary: exact-head tests, a second authenticated full fetch, clean
  independent candidate verification, reviewer-authenticated PR, merge, and
  live Pages/Connect proof are still required before the refreshed data can
  replace production.

## 2026-08-03 EDT - Connect startup recovery / Codex

- Merge `091a97c74ca287d68aeda5cf644246e058545692` passed exact-head CI and
  GitHub Pages, but the public Connect content returned Posit's `Startup Error`
  page after automatic publication. The full Water refresh was held; no new NEON
  candidate was dispatched or published against the failed runtime.
- The merged six-file runtime was independently cold-sourced with isolated
  home/cache/tmp and `LC_ALL=C`. It returned a `shiny.appobj` with the exact
  reviewed receipts: 48 collapsed / 99 represented unit rows quarantined,
  11,679 labels filled, 198 plausibility exclusions, and zero PRPO high-variance
  exclusions. This ruled out an ordinary local top-level source failure from the
  manifest file set, locale, committed data, or scientific contract; exact Ubuntu
  and real Connect proof remained required.
- The evidence isolated the leading recovery boundary to package restoration or
  package/runtime compatibility: the failed manifest retained the
  same 103 package names but changed 35 versions and encoded `classInt`, `raster`,
  `s2`, `sf`, `sp`, `terra`, `units`, and `wk` as direct URL/source records. The
  prior healthy Water manifest and healthy suite siblings used zero URL records.
- The recovery preserves all merged scientific/data logic and every data byte;
  the only app change computes and publishes readiness/receipt metadata. It
  restores the prior known-good package records from source commit
  `31b2e921a80aa262741c44f2282c781f394e1a90`, normalizes both repository fields to
  the fixed Posit jammy `2026-07-15` snapshot, and records them in
  `config/connect-manifest-packages-v1.json`. `write_manifest.R` regenerates only
  the exact six file checksums, refuses dependency-name drift, overlays the lock,
  requires R 4.5.2 / locale C / 103 standard CRAN records, forbids URL and moving
  repositories, and retains terra 1.8-50 for the documented GDAL boundary.
- The independent candidate verifier now requires semantic identity with the lock.
  Adversarial fixtures cover package removal, version mutation, URL-source drift,
  and moving repositories in addition to the existing scientific/data attacks.
- A new required `connect_cold_start` job derives all `name@version` specs from the
  lock, restores the complete graph in a clean Ubuntu 22.04/R 4.5.2 job, verifies
  every installed version, cold-sources only the six manifest files, starts a real
  localhost Shiny process, and requires `water-chemistry-v1` from HTTP. The normal
  producer also runs the six-file source/HTTP gate before packaging.
- `.github/workflows/post-deploy.yml` now waits through Connect cold start after
  every main publication, rejects `Startup Error` even when returned with HTTP
  200, requires the Water readiness marker plus an exact receipt derived from all
  six committed runtime checksums, checks Pages, and maintains a production-health
  issue on failure/recovery. Its bounded retry budget leaves explicit margin for
  outage-issue handling before the 35-minute job timeout.
- Local evidence: package-lock, allowlist, unit-contract, and backup-recovery tests
  passed; the exact six-file source and localhost HTTP boot passed with the receipts
  above; changed R and shell files parse; both workflows parse as YAML; and
  `git diff --check` passes. The full index/adversarial verifier remains intentionally
  delegated to exact-head Ubuntu CI because the promoted search-index bytes contain
  Linux/OpenBLAS floating representations that do not exact-recompute on macOS.
- Required release boundary: exact-head clean-restore CI, independent review, merge,
  real Connect semantic recovery, then, and only then, the held full NEON refresh.

## 2026-08-03 EDT - manifest allowlist and unit-contract follow-up / Codex

- Audited scheduled run 30821462254 at source
  `31b2e921a80aa262741c44f2282c781f394e1a90`. The NEON pull and scientific
  build completed (200,963 observations, 34 analytes, all 34 canonical sites,
  15,735 below-detection flags, through 2026-07-15, `partial = FALSE`), but the
  producer failed closed before packaging with `Manifest runtime file allowlist
  changed.` No producer artifact, review branch, or production update exists.
- Confirmed the exact manifest drift: `save_bundle()` preserves the old bundle
  as `data/neon_swc_YYYYMMDD-HHMMSS.rds`, while `write_manifest.R` globbed every
  top-level `data/*.rds`. A real full download therefore swept that one recovery
  backup into `manifest.json`; a skip-download build could not reproduce it.
  The backup is legitimate recoverability state, not contamination, and remains
  untouched and gitignored.
- Replaced the wildcard with one explicit six-file runtime contract:
  `app.R`, `helpers.R`, `scripts/water_unit_contract.R`, `data/codebook.csv`,
  `data/neon_swc.rds`, and `data/search_index.rds`. A base-R regression creates a timestamped backup,
  `analyte_coverage.csv`, and a stray `www` file and proves none can enter; it
  also proves a missing required runtime file fails closed. The independent
  verifier now prints the exact missing and unexpected sets on drift.
- Corrected a separate scientific-contract defect before allowing another full
  refresh. The audit evidence established that the sparse
  `microgramsPerLiter` labels on otherwise-mg/L analytes are attached to
  mg/L-magnitude values (TP 0.057, not 57). The builder had nevertheless divided
  those values by 1,000. The revised contract pins the exact presentation target
  for all 34 established analytes. The 31 external-lab analytes carry row-level
  labels and are transition-guarded. The three field-derived analytes
  (`waterTemp`, `dissolvedOxygenField`, `specificConductanceField`) arrive as
  value columns without per-row unit labels, so their units are explicit fixed
  extraction assumptions rather than observed upstream-transition receipts.
  Only missing labels on 12 named lab analytes may be filled, and only when the
  target label is also observed. Non-missing mismatches are never relabelled or
  numerically converted.
- The 36 known WALK-2019 alternate-label groups are bounded to their exact
  site/date/analyte/source-label identities and source-row maxima, then
  quarantined with a sorted SHA-256-bound receipt. Any first sparse mismatch at
  a new identity, any count increase, any all-at-once target change, any unknown
  analyte, or any unregistered missing label fails closed under
  `unit_policy = explicit-targets-audited-exclusions-value-invariant-v3`.
- Independent review found that the 12 collapsed TPC/TPN `milligram` groups
  cannot be label-only repairs. The current [revision-H NEON guide](https://data.neonscience.org/api/v0/documents/NEON_waterChem_userGuide_vH)
  supersedes the older F.1 text, and the current [official product change log](https://data.neonscience.org/api/v0/products/DP1.20093.001)
  says all EcoCore particulate C/N data were converted from `milligrams` to
  `microgramsPerLiter`. The residual labels are therefore unresolved legacy unit
  anomalies, not proven masses. Their exact 12 identities remain conservatively
  quarantined with EcoCore_CSU provenance and count bounds pending source
  reconciliation; no conversion is inferred.
- The shared runtime boundary now protects the exact legacy bundle before new
  data lands. It removes the same 48 collapsed mismatch identities (36 WALK
  concentration-label groups plus 12 TPC/TPN groups, representing 99 source
  rows) from the app, exports, metadata, wide matrix, and search index. Unknown
  identities, duplicate collapsed identities, or replicate-count growth fail
  closed. Numeric values are unchanged. The runtime policy is itself a required
  manifest file, so app and index cannot drift onto different rules.
- The executable fixture proves audited TP and TPC mismatches are excluded rather
  than divided or relabelled, missing UV metadata is filled without value change,
  and all receipts are deterministic. It rejects the first 57-µg/L transition
  row among 1,000 mg/L rows, Ca/ANC lab-label transitions, unknown analytes,
  unaudited identities, increased identity counts, unexpected TPC/TPN laboratory
  provenance, fractional counts, and receipt tampering. A real `field_raw`
  fixture proves the three fixed field extraction units and values. Kept numeric
  values must remain identical and `n_unit_values_changed` must be exact `0L`.
- Receipt-free validation is not event-based. It is allowed only when the
  candidate SHA-256 is the exact known legacy bundle
  `dce312128e4392aaecdba535bc92be5d9ae8f1dc0e938745b530bc2a4f7f0868`
  **and** equals the bundle independently extracted from the immutable PR base or
  current `main`. Unknown verifier flags, a typoed strict flag, and extra
  positional arguments fail before candidate inspection. This closes both the
  code-PR and manual-skip legacy bypasses.
- Full fetch and cache-only builds both regenerate the versioned static
  `data/codebook.csv`. The independent verifier checks its header/version,
  exported-column section (including every exact allowed-value, definition, and
  NA-semantics string), exact analyte roster, target units, coverage counts,
  below-detection provenance, build date, and product against the candidate
  bundle; a recomputed manifest checksum cannot bless semantically stale bytes.
- The independent verifier also reconstructs both search-index tables from the
  fail-closed runtime rows and current plausibility gate, then exact-compares all
  values, statistics, years, site metadata, labels, units, counts, and row order.
  It requires all 18 directly imported or namespace-used runtime packages, not a
  representative subset. Adversarial tests prove that tampered index means and
  counts, false codebook text, and a missing direct dependency remain rejected
  even after the attacker regenerates every manifest checksum.
- Pull-request validation preserves the committed index, codebook, and manifest
  before extracting the producer artifact. After independent validation and
  artifact upload, it byte-compares those committed files with the validated
  rebuild and fails with an exact promotion instruction on any mismatch. Thus a
  PR cannot turn green by validating regenerated bytes while leaving stale bytes
  in its immutable head.
- Build receipts now require exact integer scalars for observation, site,
  analyte, below-detection, and index totals, exact logical `partial = FALSE`,
  and reconciliation against the candidate tables. Fractional/coerced counts,
  `NA`/string partial flags, and tampered totals fail independently.
- `save_bundle()` now writes and hashes pending bytes first, refuses a colliding
  timestamped backup, verifies the old-byte copy before promotion, verifies the
  promoted hash, and restores the verified backup if promotion fails. The
  executable regression proves both collision safety and forced partial-promotion
  failure: the prior bytes are restored exactly, pending bytes are cleaned up,
  and the verified recovery backup is preserved.
- Production-baseline impact audit (the committed 196,856-observation bundle):
  48 collapsed rows: 36 across NH4-N (5), NO2-N (8), NO3+NO2-N (3), Ortho-P (8),
  TDP (6), and TP (6) carry the affected alternate label. Six are singleton
  records that the old policy would definitely shrink 1,000-fold; 30 collapse
  multiple raw replicates, so their exact old-policy output effect cannot be
  reconstructed from the collapsed bundle alone. The repaired policy changes
  **zero values**. The shared runtime boundary fills 11,679 registered missing
  labels in the committed collapsed bundle, primarily UV254/UV280, and excludes
  the 48 mismatch groups. The 12 TPC/TPN groups represent 30 source rows and are
  unresolved anomalies. This repair changes app/runtime/index policy, builder,
  verifier, tests, and documentation, but does not mutate the committed source
  bundle. Production remains on its last known-good release until exact-head CI,
  review, merge, and deployment complete.
- The failed full build was +4,107 observations and +182 below-detection flags
  versus the committed baseline, retained 34 sites/34 analytes, and advanced the
  data-through date from 2026-05-21 to 2026-07-15. Because verification stopped
  before packaging, GitHub retained no candidate artifact from which to compute
  finer per-analyte deltas. After human review and merge of this code-only
  repair, a new full refresh must produce an independently validated artifact;
  reviewers must inspect its exact unit receipt and metric deltas before merging
  the data candidate. Do not dispatch or merge automatically.
- Independent review rejected initial head `a6c3f509` before merge for a modal
  transition risk, legacy receipt bypass, fail-open CLI/count parsing, unchecked
  backup creation, incomplete established-unit targets, and invalid TPC/TPN mass
  relabelling. A second pre-commit review then rejected stale codebook packaging,
  fail-open build receipts, an overstated 34-analyte transition claim, unsafe
  legacy-runtime relabelling, superseded particulate rationale, an untested
  restore branch, and contradictory docs. A third review of snapshot `ffb727f`
  rejected fail-open search-index semantics, incomplete tidy-codebook text and
  runtime-dependency validation, PR validation of regenerated rather than
  committed derived bytes, and three stale documentation statements. This
  working tree addresses all three review rounds; fresh independent review and
  exact-head CI are still required before merge.
- Local release gate passed on the complete working tree: runtime-allowlist,
  producer-unit/runtime, independent-verifier adversarial, and forced-promotion
  recovery regressions; all 16 app/helper/script/test R files parsed; workflow
  YAML parsed and all 14 embedded shell `run` blocks passed `bash -n`; and
  `git diff --check` passed. The exact verifier accepted the immutable legacy
  bundle at 196,856 observations, 34 analytes, 34 sites, through 2026-05-21,
  SHA-256 `dce312128e4392aaecdba535bc92be5d9ae8f1dc0e938745b530bc2a4f7f0868`.
  An isolated app boot produced 196,808 retained rows, 48 quarantined collapsed
  groups / 99 represented source rows, 11,679 registered missing-label rewrites,
  198 plausibility exclusions, and zero PRPO high-variance exclusions. Repeated
  index/codebook/manifest generation was byte-identical. Exact-head GitHub
  Actions remains the required Linux/R-4.5.2 proof.

## 2026-08-03 EDT - scheduled refresh recovery candidate / Codex

- Audited scheduled run 30736639401: the NEON pull completed with 200,963
  observations across all 34 sites and through 2026-07-15, but the derived-index
  step failed because the workflow had never installed plotly. No candidate was
  published and production remained on the prior committed bundle.
- Added the complete runtime-manifest dependency set under pinned Ubuntu 22.04,
  R 4.5.2, and the 2026-07-15 Posit snapshot, including the suite's fixed
  geospatial source closure. Manifest regeneration now records that same dated
  snapshot rather than silently rewriting package sources to moving latest.
- Replaced the legacy direct-to-main push with a read-only producer, a clean
  independent validator, and a write-scoped publisher that can update only
  automation/water-chemistry-data-refresh. It never creates a PR or writes main;
  it emits an exact branch/SHA/run/compare receipt for a repository write user.
- Pull requests now validate the immutable PR head rather than GitHub's synthetic
  merge SHA. PR runs cannot fetch NEON or enter the publisher; `NEON_TOKEN` exists
  only on the scheduled/manual full-fetch step.
- Strengthened the release boundary from a 90% floor to the exact canonical
  34-site roster, no observation shrink, no data-through regression, and
  partial == FALSE. The independent verifier also checks bundle/index schemas,
  source-derived provenance, manifest runtime allowlists, and every manifest MD5.
- Removed wall-clock churn from data/search_index.rds: its build identity now
  derives from data/neon_swc.rds, so a skip-download run is byte-stable.
- At that initial recovery stage, the candidate intentionally changed workflow,
  verifier, build guard, and documentation only. The later unit-contract follow-
  up above supersedes that scope and also changes runtime policy/app/index,
  source ingest, codebook generation, adversarial tests, and documentation.
- Manifest rewriting now replaces residual `cran.rstudio.com` `RemoteRepos` as
  well as moving CRAN/RSPM `latest` URLs, and the verifier rejects any recurrence.
- Local evidence: the workflow parses as YAML; all 11 embedded run blocks pass
  bash -n; every changed R file parses; and git diff --check passes. A temporary
  candidate with source-derived index provenance and refreshed manifest MD5s
  passed the verifier at 196,856 observations, 34 analytes, and all 34 sites.
  At that initial stage, the tracked old index/manifest were intentionally left
  untouched for pinned regeneration and remained fail-closed under the then-new
  exact verifier. The later unit-contract follow-up above regenerated both and
  supersedes that historical state.
- Required next proof: exact-head CI, merge of this code-only repair, then one
  full pinned refresh whose independently validated candidate is reviewed and
  merged before production/Connect verification.

## 2026-08-07 13:45 MST - artistic living-poster cover / Claude

- Replaced the old constellation-style `docs/index.html` with the suite's
  living-poster cover language, closing Water's status as the suite's only
  no-art cover. New: split poster hero with the serif question headline
  "What's in the water?" (cyan accent line, h1 aria-label carries the full
  sentence), lead drawn from the previous cover's own copy ("pick a site, pick
  an analyte like nitrogen or salt..."), single cyan pill CTA "Pick a water
  body" to the existing Connect app URL, generated vintage-etching stream
  artwork (sensor probe + sample bottles; decorative only, depicts no data),
  cream honesty footer. Zero JavaScript and system fonts only (the old cover's
  Google Fonts load and inline JS are gone).
- Preserved verbatim: the full "How it stays honest" body, the CC BY 4.0
  licensing paragraph, the non-affiliation language, mailto contact, GitHub
  link, canonical URL, Connect launch URL, DP1.20093.001 provenance, and the
  34-aquatic-site count. og-image.png regenerated from the new art at 1200x630
  (same filename, so existing references keep working). New assets:
  docs/assets/water-living-poster.png (1672x941) + .webp (1672w/840w).
- Cover-only change: no app, data, manifest, workflow, or science byte
  changed. Verified with headless Chromium at 1440/1920/800/390/320 widths:
  no horizontal overflow, h1 exactly two lines everywhere, art-first stacking
  below 960px, 44px+ controls, reduced-motion/contrast/forced-colors blocks,
  meaningful image alternatives, no figcaption, no cover-art disclaimer.
- Style provenance: the layout/tokens mirror the suite covers (Small Mammal,
  Mosquito, Inverts) and the Driver hub cover merged earlier today
  (NEON-Driver-Cascade PR #66); the hub's Water card question now matches this
  cover's actual headline.
- Next action: merge the cover PR to main, verify the live Pages root and
  og-image, then update the Driver hub's Water card skin to wear this art.
