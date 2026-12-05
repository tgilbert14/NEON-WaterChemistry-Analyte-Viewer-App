# Project status: NEON Water Chemistry Analyte Viewer

> Read this before flagging anything. Maintained by `triage` and by the app's owner session after every
> review or ship. The **Deliberately deferred** section is binding: a cold-boot agent does not re-flag what it
> lists. Suite doctrine: https://github.com/tgilbert14/NEON-Driver-Cascade/blob/master/docs/neonize-playbook.md
> (this repo's `docs/neonize-playbook.md` is a pointer once PR #24 merges). App authority: `docs/BUILD-TEST-HANDOFF.md`,
> `DEPLOY.md`, `docs/EXPERT-REVIEW.md`.

As of: 2026-12-04 · Version: `main` @ `ff58473` (2026-10-28) · Stage: live; the December polish PR #31
(`polish/2026-12-cleanup`, draft) and the 2026-11-07 refresh candidate are both waiting

## Release and data state

| Item | Value | How to check |
|---|---|---|
| Live app | https://019ebf59-b2ff-a20a-cb35-6d227ca6261a.share.connect.posit.cloud/ | TG-Data-Apps `monitoring/sites.tsv` |
| Cover | https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/ | |
| Deployed revision | `ff58473`: the live `ddl-runtime-receipt` equals the receipt of `main`'s manifest (checked 2026-12-04; post-deploy run 40790134504 green), and the suite probe reports "receipt matches HEAD" (2026-12-05). The 2026-12-04 "live != HEAD" came from a TG-Data-Apps checkout older than TG-Data-Apps #144 (2026-10-27), whose roster lists six receipt files for `water-chem` instead of eight | `scripts/post_deploy_smoke.sh` |
| NEON product | `DP1.20093.001` · `RELEASE-2026` (DOI https://doi.org/10.48443/7b2c-ga32) for 2012-01-31 to 2024-12-18, plus `PROVISIONAL` from 2025-01-06 | the bundle's `built$neon_releases` |
| Data through | main: 2026-10-07 (bundle built 2026-10-26, merged in PR #26 on 2026-10-28). Review candidate: 2026-10-21 | the landing view's "Data through" line |
| Review branch | `automation/water-chemistry-data-refresh` @ `1c56a94` from scheduled run 42376648119 (2026-11-07): ahead 1, behind 0; bundle, search index, codebook and manifest; +768 provisional rows, none removed; issue #30. No PR was opened, so it has had no exact-head checks | `gh api repos/tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App/compare/main...automation/water-chemistry-data-refresh` |
| Last executed refresh | scheduled run 42376648119 (2026-11-07, week 1) published the candidate; the runs of 11-14, 11-21 and 11-28 skipped at the calendar gate. The next week-1 run is 2026-12-05; it replaces the candidate only if the snapshot-only `cran:` setting is on `main` by then (see Now) | TG-Data-Apps `node .claude/scripts/neon-suite-probe.mjs --app water-chem` |
| 60-day schedule cutoff | 2026-12-27 from the main head commit (2026-10-28); any merge to `main` resets it | the probe |
| Suite lint | 1 red, 0 yellow on `main` and on the polish branch, 2026-12-04: L16, `docs/neonize-playbook.md` is missing until PR #24 merges | TG-Data-Apps `node .claude/scripts/neon-suite-lint.mjs --app water-chem --worktree` |
| Open PRs | #31, the December polish PR (draft); #24 (playbook pointer, independent of it) | `gh pr list --repo tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App` |
| Open issues | #30 refresh ready for review; #29 NEON change log 116804 (Br, Cl, F at all sites, 2017-11-02 to 2023-10-17) not yet dispositioned | `gh issue list --repo tgilbert14/NEON-WaterChemistry-Analyte-Viewer-App` |

## Now (P1: blocks a ship, a refresh, a demo or a user)

- [ ] Land the snapshot-only `cran:` setting on every `setup-r` step on `main` (PR #31, or that commit alone). Without it the build fails closed in `scripts/write_manifest.R` ("Added: watcher": `setup-r`'s moving CRAN mirror serves shiny 1.15.0 to a fresh install), so the 2026-12-05 13:17 UTC run publishes nothing; if the fix lands after that, dispatch a full refresh (`skip_download` false) · owner Tim · evidence: PR #31 refresh run 47459299802
- [ ] Let the next full refresh rebuild the review branch, open its PR, wait for the exact-head checks and merge it. It and the polish PR merge in either order: a test merge of the polish branch with the current candidate `1c56a94` had no conflicts and all eight manifest checksums matched the merged files; let CI rerun on whichever merges second · owner Tim · evidence: issue #30, PR #31
- [ ] Disposition NEON change log 116804 in `config/neon-product-watch.json` (58% of the bundle's Br, Cl and F rows fall in its window) · owner brooke, then Tim · evidence: issue #29

## Next (P2: real, not urgent)

- [ ] Set `CARTO_BASEMAP_KEY` as a Connect content variable and republish; the app serves the Esri grey fallback until then · owner Tim · evidence: `DEPLOY.md`
- [ ] Update any TG-Data-Apps checkout older than #144 before probing the suite: its `.claude/neon/suite.json` lists six receipt files for `water-chem`, so it reports live != HEAD on a live app that matches (current `main` lists all eight) · owner Tim · evidence: `scripts/runtime_manifest_files.R`
- [ ] Specific conductance has 15 values under 5% of their site median that pass the physical-range floor of 0.5 µS/cm (12 field, 3 lab; for example ARIK field 0.60 and 3.20 µS/cm against a site median of 504.5); a low-side site-relative bound is brooke's call · owner brooke · evidence: the December polish handoff entry
- [ ] A ruleset on `main` (pull request required, 0 approvals, no force-push or deletion; required checks `ci / static` and `ci / r-tests`) · owner Tim · evidence: suite audit appendix, branch-protection finding
- [ ] Confirm the 86804 TPC/TPN window on a tokened pull with `laboratoryName` (the 108 remaining rows are single replicates) · owner brooke · evidence: `config/neon-product-watch.json`

## Later (P3: polish)

- [ ] Re-lock shiny 1.14.0 and bslib 0.11.0 (the suite versions) in a dedicated, reviewed lock update
- [ ] Censored-data estimators (Kaplan-Meier or ROS) for site medians where more than half the record is below detection; today the app reports "mostly below DL" instead of a number
- [ ] An optional "fit after the 2019 method change only" toggle on the STL view

## Deliberately deferred (DO NOT re-flag: decided, with the reason)

- **SRER as the default site**: not applicable. SRER has no aquatic site; the default is SYCA (Sycamore Creek, AZ, D14), the Arizona aquatic site. Decided by the owner session on 2026-10-26. Reopen when NEON adds an aquatic site at SRER.
- **Release-pinned fetch (`?release=RELEASE-2026`)**: deferred because pinning would drop every provisional month (all of 2025 and 2026, 37,897 rows in the review candidate) and shrink the record, which the refresh guard refuses. The app records each row's release and cites RELEASE-2026 plus the provisional data instead. Decided by the owner session on 2026-10-26. Reopen when Tim wants released data only.
- **shiny/bslib lock bump**: deferred because the repo's contract makes a dependency change a separately reviewed lock update and Connect rebuild; no defect is attributed to shiny 1.13.0 or bslib 0.10.0. Decided by the owner session on 2026-10-26. Reopen with a dedicated lock PR.
- **NEON change-log 116504 (REDB ALK/ANC 2024-08-13 to 2026-05-26 erroneous)**: no data change. The bundle's ANC is the external lab's and ends 2020-03-19; ALK is not ingested. Decided by the owner session on 2026-10-26. Reopen if the producer ever ingests domain-lab titrations.
- **Suite decisions already settled (never re-flag in this repo):** the review-branch refresh contract (a person's merge of the review branch is the deploy; no workflow pushes the watched branch); `skip_download` runs may publish to the review branch; terra pinned at 1.8-50; `neonUtilities` out of `manifest.json`; SRER as the default site unless this app documents a reason (it does, above); no visible AI-art badges; the copy voice (no em dashes, no pitch, no hype, no sincerity labels, never state what the reader can already see).

## Owner decisions pending

- The Site Explorer in the in-app registry · options: list it / leave it out · recommendation: leave it out until the roster decision; the registry lists the ten Shiny explorers · asked on 2026-10-26 in `reports/status/water-chem.md`

## Recently shipped (so cold-boot agents do not re-open it)

- 2026-10-28 · the v5 bundle (data through 2026-10-07, release tags recorded) and the finish-round code · PR #26 · merge `6046f89`; post-deploy browser smoke waits for the deep link · PR #28 · merge `ff58473` · verified live (receipt matches, 2026-12-04)
- 2026-10-21 · plots no longer blank after a site change; plain page title; picker map after a deep-linked start · PR #23 · merge `87245a2` · verified live (REDB every tab, 34 markers)
- 2026-10-21 · Fe/Mn value quarantine (runtime), kickMaps handler, per-site censoring, 2019 method marker, phone legend · PR #22 · merge `817bebf` · verified live together with #23, which fixed the blank plots #22 introduced
- 2026-10-21 · refresh cron and calendar gate off the midnight edge; shared token probe · PR #21

## Keeping this file true

- "As of" and "Version" come from git, never from memory or from this file.
- An item moves to Recently shipped only with a merge SHA and a live check.
- When a deferral's reopen condition is met, move it back to Now or Next with the evidence.
