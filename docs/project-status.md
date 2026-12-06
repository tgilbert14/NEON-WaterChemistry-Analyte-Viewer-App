# Project status: NEON Water Chemistry Analyte Viewer

> Read this before flagging anything. Maintained by `triage` and by the app's owner session after every
> review or ship. The **Deliberately deferred** section is binding: a cold-boot agent does not re-flag what it
> lists. Suite doctrine: https://github.com/tgilbert14/NEON-Driver-Cascade/blob/master/docs/neonize-playbook.md
> (this repo's `docs/neonize-playbook.md` is a pointer once PR #24 merges). App authority: `docs/BUILD-TEST-HANDOFF.md`,
> `DEPLOY.md`, `docs/EXPERT-REVIEW.md`.

As of: 2026-12-05 · Version: `main` at the merge of the climate driver card, PR #38 (before it `1011b72`, 2026-12-05) ·
Stage: live

## Release and data state

| Item | Value | How to check |
|---|---|---|
| Live app | https://019ebf59-b2ff-a20a-cb35-6d227ca6261a.share.connect.posit.cloud/ | TG-Data-Apps `monitoring/sites.tsv` |
| Cover | https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/ | |
| Deployed revision | `1011b72`: `live` run 47537916040 (2026-12-05) waited until the live app served the receipt of `main`'s manifest, then ran the browser smoke; green | `scripts/post_deploy_smoke.sh` |
| NEON product | `DP1.20093.001` · `RELEASE-2026` (DOI https://doi.org/10.48443/7b2c-ga32) for 2012-01-31 to 2024-12-18, plus `PROVISIONAL` from 2025-01-06 | the bundle's `built$neon_releases` |
| Data through | main: 2026-11-17 (bundle from scheduled run 47524684722, merged in PR #36 on 2026-12-05). No review candidate is waiting | the landing view's "Data through" line |
| Review branch | `automation/water-chemistry-data-refresh` @ `923dce7` from scheduled run 47524684722 (2026-12-05), merged in PR #36 after `check` passed on that head. Ahead 0: nothing is waiting | `gh api repos/tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App/compare/main...automation/water-chemistry-data-refresh` |
| Last executed refresh | scheduled run 47524684722 (2026-12-05, week 1) published `923dce7`: data through 2026-10-07 to 2026-11-17, 216,769 to 218,851 observations, none removed, 0 value changes. The next week-1 run is 2027-01-02 | TG-Data-Apps `node .claude/scripts/neon-suite-probe.mjs --app water-chem` |
| 60-day schedule cutoff | 2027-02-03 from the main head commit (2026-12-05); any merge to `main` resets it | the probe |
| Suite lint | 1 red, 0 yellow on `main` and on the polish branch, 2026-12-04: L16, `docs/neonize-playbook.md` is missing until PR #24 merges | TG-Data-Apps `node .claude/scripts/neon-suite-lint.mjs --app water-chem --worktree` |
| Open PRs | #38, this site's climate driver on the Seasonal pattern tab, on the shared climate layer 2026-12-3 (draft). This file's 2026-12-05 state arrived with it; #35 and #37 are merged | `gh pr list --repo tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App` |
| Open issues | #30 refresh review: its December candidate merged in PR #36 and the issue is still open; #29 NEON change log 116804 (Br, Cl, F at all sites, 2017-11-02 to 2023-10-17) not yet dispositioned | `gh issue list --repo tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App` |

## Now (P1: blocks a ship, a refresh, a demo or a user)

- [ ] With the climate driver card (PR #38) on `main`, confirm that `live` is green: the receipt now hashes twelve files, and the browser smoke needs REDB's card on the Seasonal pattern tab · owner Tim · evidence: PR #38, the 2026-12-05 handoff entry
- [ ] Disposition NEON change log 116804 in `config/neon-product-watch.json` (58% of the bundle's Br, Cl and F rows fall in its window) · owner brooke, then Tim · evidence: issue #29

## Next (P2: real, not urgent)

- [ ] Set `CARTO_BASEMAP_KEY` as a Connect content variable and republish; the app serves the Esri grey fallback until then · owner Tim · evidence: `DEPLOY.md`
- [ ] When PR #38 merges, add `R/climate.R`, `data/annual_signals.rds`, `data/climate_aquatic.rds` and `data/driver_priors.csv` to the `water-chem` receipt files in TG-Data-Apps `.claude/neon/suite.json` (its `main` lists eight on 2026-12-05); until then the suite probe reports live != HEAD on a live app that matches · owner Tim · evidence: `scripts/runtime_manifest_files.R`
- [ ] Specific conductance has 15 values under 5% of their site median that pass the physical-range floor of 0.5 µS/cm (12 field, 3 lab; for example ARIK field 0.60 and 3.20 µS/cm against a site median of 504.5); a low-side site-relative bound is brooke's call · owner brooke · evidence: the December polish handoff entry
- [ ] A ruleset on `main` (pull request required, 0 approvals, no force-push or deletion; required check `check / check`) · owner Tim · evidence: suite audit appendix, branch-protection finding
- [ ] Confirm the 86804 TPC/TPN window on a tokened pull with `laboratoryName` (the 108 remaining rows are single replicates) · owner brooke · evidence: `config/neon-product-watch.json`

## Later (P3: polish)

- [ ] Censored-data estimators (Kaplan-Meier or ROS) for site medians where more than half the record is below detection; today the app reports "mostly below DL" instead of a number
- [ ] An optional "fit after the 2019 method change only" toggle on the STL view

## Deliberately deferred (DO NOT re-flag: decided, with the reason)

- **SRER as the default site**: not applicable. SRER has no aquatic site; the default is SYCA (Sycamore Creek, AZ, D14), the Arizona aquatic site. Decided by the owner session on 2026-10-26. Reopen when NEON adds an aquatic site at SRER.
- **Release-pinned fetch (`?release=RELEASE-2026`)**: deferred because pinning would drop every provisional month (all of 2025 and 2026, 37,897 rows in the review candidate) and shrink the record, which the refresh guard refuses. The app records each row's release and cites RELEASE-2026 plus the provisional data instead. Decided by the owner session on 2026-10-26. Reopen when Tim wants released data only.
- **NEON change-log 116504 (REDB ALK/ANC 2024-08-13 to 2026-05-26 erroneous)**: no data change. The bundle's ANC is the external lab's and ends 2020-03-19; ALK is not ingested. Decided by the owner session on 2026-10-26. Reopen if the producer ever ingests domain-lab titrations.
- **The climate card tests within one design era**: a water year from before a documented design change that alters the yearly number is left out of the test (thin, with the reason in its note): SYCA through water year 2022 (the reach move of January 2022), and BARC, CRAM, LIRO, PRLA, PRPO and SUGG through 2018 (inlet and outlet samples pooled with the lake's). The rule is `ANNUAL_SIGNALS_ERAS` in `scripts/annual_signals.R`. Decided by the suite lead on 2026-12-05 in PR #38. Reopen when NEON logs another design change to conductance or DOC (the feed test fails until the table has it).
- **Suite decisions already settled (never re-flag in this repo):** the review-branch refresh contract (a person's merge of the review branch is the deploy; no workflow pushes the watched branch); `skip_download` runs may publish to the review branch; terra pinned at 1.8-50; `neonUtilities` out of `manifest.json`; SRER as the default site unless this app documents a reason (it does, above); no visible AI-art badges; the copy voice (no em dashes, no pitch, no hype, no sincerity labels, never state what the reader can already see).

## Owner decisions pending

- The Site Explorer in the in-app registry · options: list it / leave it out · recommendation: leave it out until the roster decision; the registry lists the ten Shiny explorers · asked on 2026-10-26 in `reports/status/water-chem.md`

## Recently shipped (so cold-boot agents do not re-open it)

- 2026-12-05 · sampling changes on every water chart, month-balanced medians, and how each site was sampled · PR #35 · merge `1011b72` · verified live (`live` run 47537916040)
- 2026-12-05 · the lock and `manifest.json` record the 103 packages `check` installs (shiny 1.14.0, bslib 0.11.0, sf 1.1-1; `terra` stays at 1.8-50) · PR #37 · merge `4432d94` · verified live (`live` run 47534936039)
- 2026-12-05 · December data: through 2026-11-17, 218,851 observations (+2,082), from scheduled run 47524684722 · PR #36 · merge `dad0ead` · verified live (`live` run 47532348741)
- 2026-12-05 · `refresh-data.yml` runs on its schedule and by hand only; pull requests run `check` · PR #34 · merge `36e2b82` · verified live (`live` run 47531733944)
- 2026-10-28 · the v5 bundle (data through 2026-10-07, release tags recorded) and the finish-round code · PR #26 · merge `6046f89`; post-deploy browser smoke waits for the deep link · PR #28 · merge `ff58473` · verified live (receipt matches, 2026-12-04)
- 2026-10-21 · plots no longer blank after a site change; plain page title; picker map after a deep-linked start · PR #23 · merge `87245a2` · verified live (REDB every tab, 34 markers)
- 2026-10-21 · Fe/Mn value quarantine (runtime), kickMaps handler, per-site censoring, 2019 method marker, phone legend · PR #22 · merge `817bebf` · verified live together with #23, which fixed the blank plots #22 introduced
- 2026-10-21 · refresh cron and calendar gate off the midnight edge; shared token probe · PR #21

## Keeping this file true

- "As of" and "Version" come from git, never from memory or from this file.
- An item moves to Recently shipped only with a merge SHA and a live check.
- When a deferral's reopen condition is met, move it back to Now or Next with the evidence.
