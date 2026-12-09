# NEON Water Chemistry Analyte Viewer

A Shiny app for the [National Ecological Observatory Network's](https://www.neonscience.org/)
surface-water chemistry: the lab and field-probe measurements NEON takes at its 34 aquatic sites,
from desert streams to arctic lakes. Pick a site and two of its analytes (specific conductance,
acid neutralizing capacity, nitrate, dissolved oxygen and 30 more) to see how they move through
time, how closely they track each other, what else at the site moves with them, their seasonal
cycle, and how the site compares with another site or with the whole network. The app runs from a
bundle of NEON data that ships with it, and every statistic shows its sample size.

[![Shiny](https://img.shields.io/badge/built%20with-Shiny-1f9bcf?logo=rstudio)](https://shiny.posit.co/)
[![R](https://img.shields.io/badge/R-4.5.2-276DC3?logo=r)](https://www.r-project.org/)
[![Data](https://img.shields.io/badge/data-NEON%20DP1.20093.001-1a7f37)](https://data.neonscience.org/data-products/DP1.20093.001)

**Live:** the [Posit Connect Cloud app](https://019ebf59-b2ff-a20a-cb35-6d227ca6261a.share.connect.posit.cloud/)
and the [landing cover](https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/).
The app sleeps between visits on the free tier; the first load after a quiet spell takes a few seconds.

![The first screen: a national map of NEON's 34 aquatic sites coloured by specific conductance, with a "Try the flagship example" button above it](assets/hero-first-screen.jpg)

---

## Use it in a minute

1. **Pick a site.** The map is coloured by the analyte in **Colour the map by** (darker is a higher
   site median; grey means not measured there, or mostly below the detection limit). Tap a dot for
   its median and record size, then press **Explore this site**. **Try the flagship example** loads
   Sycamore Creek, Arizona, comparing specific conductance with acid neutralizing capacity (ANC).
   The second analyte is under **Fine-tune the comparison**, below the map.

   ![Sycamore Creek's popup on the map: the site's median specific conductance, its record size, and the Explore and About buttons](assets/walkthrough-01-pick-a-site.jpg)

2. **Read the overview.** The cards give each analyte's latest value with its month and sample
   count, and their Spearman correlation with a 95% interval and the number of paired dates. The
   band below names the site, the window and how current the data are, and holds **Change site**,
   the PDF **Report**, and an amber chip that counts the extreme values left out of the analysis
   (click it to audit them).

   ![The overview for Sycamore Creek: latest-value cards with sparklines, a correlation card reading 0.87 on 54 paired samples, the context band and the tab bar](assets/walkthrough-02-overview.jpg)

3. **Test the relationship.** **Relationship** fits a least-squares line to the samples taken on
   the same dates and reports R², adjusted R², slope, n, the p-value and a lag-1 autocorrelation
   check. Tap a point to pin its values; **Save chart with pins (PNG)** keeps them in the image.

   ![ANC plotted against specific conductance with a fitted line and 95% band, one sample pinned with its values, and fit statistics beside it: R² 0.732 on 54 paired samples](assets/walkthrough-03-relationship.jpg)

4. **Screen every other analyte.** **Correlations** ranks how strongly each analyte at the site
   moves with the main one. Grey rows rest on fewer than 8 paired samples or are 25% or more below
   detection. **Show all analytes** opens the full table, and **Adjusted p** adds
   Benjamini-Hochberg q values and an effective-n p-value to it.

   ![A lollipop chart of Spearman correlations between specific conductance and 18 other analytes at Sycamore Creek, led by dissolved inorganic carbon, magnesium and ANC](assets/walkthrough-04-correlations.jpg)

5. **See the seasonal cycle.** **Seasonal pattern** shows each month's spread as a box plot and
   splits the monthly record into a trend and a repeating seasonal cycle (STL). The chart says how
   many months were filled in by interpolation. Below it, **This site's climate driver** sets the
   site's yearly specific conductance (or dissolved organic carbon, where that has a stated
   driver) against the weather it is expected to follow, and says what the record shows so far.

   ![Monthly box plots of specific conductance at Sycamore Creek beside an STL chart of observed values, trend, and trend plus seasonal cycle](assets/walkthrough-05-seasonal.jpg)

6. **Take the data with you.** **Data** is the table behind every tab for this site and window.
   The buttons download a PDF report, tidy and wide CSVs, the data dictionary, the codebook and a
   QC report of every excluded value.

   ![The Data tab: the wide table of samples by date with download buttons for the PDF report, tidy CSV, wide CSV, dictionary, codebook and QC report](assets/walkthrough-06-data.jpg)

## Highlights

**Two analytes through time.** **Compare** puts both series on one time axis, either standardized
(each to mean 0, SD 1, to compare shape) or on two raw axes. Open markers are below-detection
samples NEON reported with a value; ticks along the bottom are non-detects reported without one.
A dashed line marks NEON's July 2019 lab method change for the nutrients it affected, and grey
shading marks provisional data.

![Specific conductance and ANC at Sycamore Creek as standardized series from 2017 to 2026, with the provisional months shaded](assets/highlight-compare.jpg)

**Predictor.** A generalized linear model estimates the main analyte from the three analytes most
correlated with it at the site. Move the sliders for a live estimate; the card reports the
cross-validated error next to a mean-only baseline, and the histogram shows where the estimate
falls among the observed values.

![The Predictor tab: sliders for DIC, magnesium and ANC, an estimate of 480.2 µS/cm, a cross-validated RMSE of 34.8 against 159 for the baseline, and a histogram of observed values](assets/highlight-predictor.jpg)

**Two sites.** The same analyte at the chosen site and any other site, over the same window.

![Specific conductance at Sycamore Creek, Arizona and Arikaree River, Colorado from 2017 to 2026 on one chart](assets/highlight-two-sites.jpg)

**Search the network.** Find sites whose median is above, below or between values you set, or rank
every site for an analyte, then jump to one. Medians leave out implausible extremes and show the
share of samples below detection.

![The Search tab: sites whose median specific conductance is above 116 µS/cm, 17 of 34, led by Prairie Pothole, Prairie Lake and Pringle Creek](assets/highlight-search.jpg)

**Also:** a dark theme; a shareable link for every view (`?site=SYCA&main=...&sec=...`); a
returning visitor lands back on their last site; the **NEON note** button lists NEON change-log
entries that affect the site's record; **Save card (PNG)** saves the overview cards; and the whole
flow works on a phone.

<img src="assets/phone-first-screen.jpg" width="300" alt="The first screen on a phone: the title, a one-line description, the data-through date, the flagship button and the top of the site map">

## How the numbers work

The definitions below are the app's own (its help text and code). Each number in the app carries
its sample size.

| Number | Definition | Caveat |
| --- | --- | --- |
| Latest value (overview cards) | The most recent value of the analyte at the site in the window, with its month, the number of samples, and how many were below the detection limit. | The month matters: an analyte can stop being sampled (at Sycamore Creek the latest ANC is from March 2020). |
| Spearman ρ (overview card, Correlations) | Whether two analytes rise and fall together, even if not in a straight line: +1 together, 0 no relationship, −1 opposite. Computed only on dates where both were sampled; n is that number of dates. The bracket is a 95% interval (Fisher z, Bonett-Wright standard error) on an effective sample size n × (1 − r<sub>x</sub>r<sub>y</sub>) / (1 + r<sub>x</sub>r<sub>y</sub>) when both series are autocorrelated in the same direction. Pearson r is shown alongside. | Rows with fewer than 8 paired samples, or with 25% or more of their matched samples below detection, are greyed and exploratory only (Helsel 2012). The screen tests about 34 analytes at once, so some low p-values appear by chance: treat it as hypothesis-generating, never confirmatory. |
| R², adjusted R², slope, p-value (Relationship) | Ordinary least squares on date-paired samples. R² is the share of the secondary analyte's variance explained by the main one; the p-value tests whether the slope differs from zero; the band is the 95% confidence interval. | These are repeated measures through time, not independent observations, so temporal autocorrelation makes the p-value optimistic (the lag-1 autocorrelation is shown). Correlation is not causation: both analytes may track a third driver such as discharge or season. |
| This site's climate driver (Seasonal pattern) | One value per water year (October to September, named by the year it ends in): the median of the monthly medians of field specific conductance, or of DOC, so each sampled month counts once. The weather is Daymet at the site's sampling point. The expected driver comes from the site's setting through the suite's stated table (`data/driver_priors.csv`), stated before any test, never picked as the best correlation. The card prints the setting, the expected driver with the result, and what the record shows so far: too few water years, no clear link, opposite to what was expected, suggestive or supported, with a permutation p-value. | No r is shown under 6 water years. A test stays within one design era. A water year is drawn hollow in the detail chart and left out of the test when fewer than three quarters of the site's usual months were sampled, when it is mostly below detection, or when it comes from before a documented design change: at SYCA before the study reach moved upstream in January 2022, and at six lakes while inlet and outlet samples were still pooled with the lake's (through water year 2018). The detail lists each year left out with its reason. Rivers, most lakes and conductance at the two Puerto Rico streams (CUPE, GUIL) have no stated driver, and the card says what it waits for (NEON discharge, lake level, storm dates). The weather record at the Puerto Rico sites does not hold Hurricane Maria (September 2017). The weather is one 1 km pixel, not the catchment: at BLDE, COMO, MCRA, REDB, TECR and WLOU the card says snow that falls higher in the catchment is not counted, and at ARIK, BLUE and SYCA that the stream drains a far larger area. An association, not a measured dilution or flushing. |
| Monthly climatology and STL trend (Seasonal pattern) | The main analyte's monthly means, split by STL (Seasonal-Trend decomposition using Loess) into a trend, a repeating seasonal cycle and a remainder. Needs at least 24 months across at least 2 years. | Interior months with no sample are linearly interpolated before decomposing, and the count is stamped on the chart; long gaps appear as smooth ramps and can understate real variability. Descriptive of the record, not a calibrated forecast. |
| Estimate, RMSE and skill (Predictor) | A `glm` on this site's records estimating the main analyte from its three most-correlated analytes, validated with repeated k-fold cross-validation. RMSE is the typical out-of-sample miss in the analyte's units; skill compares it with a mean-only baseline (+50% means half the baseline's error; negative means worse than guessing the average). | The three predictors are chosen on the full record, so the cross-validated RMSE is mildly optimistic: treat it as a floor on the true error. An interpolation aid, not a calibrated sensor. |
| Site median (Search; the map colour) | Search uses each site's median over its bundled record; the map uses the median in the chosen date window. Both leave out implausible extremes, and below-detection samples count at their reported detection-limit value. | Search greys rows 25% or more below detection and shows no median when over half are; the map draws such a site grey. |
| Extreme values excluded (the amber chip) | A value is left out of fits, trends, the predictor, the map and search when it is above its analyte ceiling (the larger of the network 99.9th percentile and 50 times the network median; for conductance, TDS, ANC, DIC and the major ions, the larger of the site's own 99.5th percentile and 30 times its median once the site has 8 values) or outside a physical range: specific conductance at or below 0.5 µS/cm, field dissolved oxygen below 0 or above 25 mg/L, water temperature at or below −1 or above 40 °C. | Every excluded value stays in the tidy CSV, flagged `implausible_extreme`, and in the QC report. |
| Below detection (every chart and count) | Where NEON reports a value for a below-detection sample it is kept (an open marker), never replaced with zero. Since spring 2022 NEON reports many non-detects with a blank concentration (change log 63904); those count in every n, show as ticks along the bottom of the time charts, and enter no fit. A value partly below detection is the mean of the replicates that were detected. | In July 2019 NEON's lab changed methods for several nutrients and lowered their detection limits (change log 37505), so a long record can mix two detection regimes; a dashed line marks the change. |

## Data

- **Product:** NEON [Chemical properties of surface water, DP1.20093.001](https://data.neonscience.org/data-products/DP1.20093.001),
  external-lab grab samples plus the field-probe readings (specific conductance, dissolved oxygen,
  water temperature) taken with them.
- **The bundle:** 34 analytes at NEON's 34 aquatic sites from 2012-01-31 on, one row per site,
  sample date and analyte (replicates averaged), refreshed through a reviewed monthly PR. The
  app's landing view prints "Data through" and its footer prints the access date, both read from
  the bundle. The build of 2026-10-26 (PR #26) held 216,769 rows through 2026-10-07.
- **Release:** rows from 2012-01-31 to 2024-12-18 are `RELEASE-2026`
  ([doi:10.48443/7b2c-ga32](https://doi.org/10.48443/7b2c-ga32)); rows from 2025-01-06 on are
  `PROVISIONAL` and can still change. The fetch is not pinned to one release: pinning
  `RELEASE-2026` would drop every provisional month (owner decision of 2026-10-26, recorded in
  [docs/project-status.md](docs/project-status.md)). Every row carries its release tag, and the
  tidy CSV and pin cards show it.
- **Cite NEON** with the lines the app prints in its footer, the About panel, both CSV exports and
  the PDF report, which carry the current access date. From the build of 2026-10-26:

  > NEON (National Ecological Observatory Network). Chemical properties of surface water
  > (DP1.20093.001), RELEASE-2026. https://doi.org/10.48443/7b2c-ga32. Dataset accessed from
  > https://data.neonscience.org/data-products/DP1.20093.001/RELEASE-2026 on 2026-10-26.
  >
  > NEON (National Ecological Observatory Network). Chemical properties of surface water
  > (DP1.20093.001), provisional data from 2025-01-06 onward. Dataset accessed from
  > https://data.neonscience.org/data-products/DP1.20093.001 on 2026-10-26. Provisional data have
  > no DOI and can still change.

- **Weather for the climate driver card:** [Daymet v4 R1](https://doi.org/10.3334/ORNLDAAC/2129)
  daily 1 km estimates at each aquatic site's sampling point, 1991 to 2025, in
  `data/climate_aquatic.rds`. It and `R/climate.R`, `data/driver_priors.csv` and
  `data/aquatic_settings.csv` are the NEON suite's shared climate layer (version 2026-12-3),
  copied byte for byte and never edited here. The yearly conductance and DOC the card tests are
  `data/annual_signals.rds` (contract `neon-annual-signals-v1`, the suite's shared yearly
  shape), built from the bundle by `scripts/build_annual_signals.R`. The cross-product Atlas does
  not read it: `docs/DRIVER-KNOWLEDGE-PACKAGE.md` keeps Water's Driver ingestion on hold.
- **License:** NEON data are released under
  [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The app derives summary metrics; the
  underlying measurements are unaltered. Unit labels are checked against reviewed targets and fail
  closed; values are never rescaled (see `scripts/water_unit_contract.R`).

## Run it locally

Tested on macOS with R 4.5.2, the version CI and the Connect package lock use.

```r
install.packages(c("shiny", "bslib", "bsicons", "shinyjs", "shinycssloaders",
                   "plotly", "DT", "leaflet", "ggplot2", "dplyr", "tidyr", "tibble",
                   "readr", "lubridate", "htmltools", "jsonlite", "digest", "cachem"))
```

Then, from the repo root:

```sh
Rscript --vanilla -e 'shiny::runApp(".", port = 7418, host = "127.0.0.1", launch.browser = FALSE)'
# open http://127.0.0.1:7418/
```

The app reads only the committed bundle in `data/`; it makes no NEON calls and needs no token.
Before you push, run the same checks CI runs:

```sh
bash ci/local.sh
```

If you changed a file the app publishes, `node ci/manifest.mjs fix` updates its checksum in
`manifest.json`. [`ci/README.md`](ci/README.md) explains each step.

The refresh workflow also cold-boots the exact files Connect deploys and checks the page over
HTTP. To run that locally (the script resets HOME, so point it at your R library):

```sh
R_LIBS_USER="$(Rscript -e 'cat(.libPaths()[1])')" WATER_CONNECT_SMOKE_PORT=7418 bash scripts/connect_runtime_smoke.sh
```

CI adds `--browser`, a Playwright pass through the app; locally that needs `npm ci` and a
Chromium for the pinned Playwright 1.55.1.

Rebuilding the bundle is a maintainer job, not needed to run the app. It pulls from NEON, so it
needs a [NEON API token](https://www.neonscience.org/resources/learning-hub/tutorials/neon-api-tokens-tutorial)
in `NEON_TOKEN` (see `.env.example`). These are the steps the refresh workflow runs:

```sh
Rscript --vanilla scripts/refresh_data.R        # pull, build data/neon_swc.rds, refuse a shrunken record
Rscript --vanilla scripts/build_search_index.R  # rebuild data/search_index.rds
Rscript --vanilla scripts/build_annual_signals.R  # rebuild data/annual_signals.rds (the climate card's years)
Rscript --vanilla scripts/write_manifest.R      # refresh manifest checksums; keeps the package lock
```

## How it refreshes and deploys

- **Deploy:** Posit Connect Cloud watches `main` and republishes on every push to it, using
  `manifest.json` (the thirteen runtime files in `scripts/runtime_manifest_files.R` and a reviewed
  103-package lock at the versions `check` installs; `terra` stays at 1.8-50, and `neonUtilities`
  is not in it). A reviewed merge
  to `main` is the deploy. The `live` workflow then waits until the live app serves the merged
  revision (its `ddl-runtime-receipt`), checks the page and runs the browser smoke. Every pull
  request has to pass one workflow, `check` ([`ci/README.md`](ci/README.md)).
- **Refresh:** `refresh-data.yml` fires every Saturday at 13:17 UTC (06:17 in Arizona) and pulls
  only in the first week of the month. It first checks the `NEON_TOKEN` secret against a NEON
  data endpoint. A read-only producer job pulls the product and builds a candidate, refusing one
  that shrinks the record; a separate validator rebuilds it from the signed replay and checks it
  against the committed bundle and the unit policy; another job cold-boots the runtime files with
  the locked packages. Only then does the publisher, the one job allowed to write, push the fixed
  review branch `automation/water-chemistry-data-refresh`. No workflow pushes `main`.
- **Review:** a notify job opens or updates the issue "Water Chemistry refresh ready for review",
  and each Saturday a reminder comments there once the branch has waited more than 14 days. A
  person opens the PR from the review branch, waits for its checks and merges it; that merge is
  the deploy.
- **Watch:** every Saturday the workflow also compares NEON's change log and releases for the
  product with `config/neon-product-watch.json` and opens one issue listing anything not yet
  reviewed.
- A manual run with `skip_download` rebuilds only what derives from the committed bundle, as a
  fast pipeline test. Details: [DEPLOY.md](DEPLOY.md) and the evidence log in
  [docs/BUILD-TEST-HANDOFF.md](docs/BUILD-TEST-HANDOFF.md).

## Repo layout

```
app.R                     the whole app: UI, server, chart and table code
helpers.R                 analyte names and units, plausibility gate, statistics, chart helpers
www/                      pin-card script and its vendored image library
data/neon_swc.rds         the NEON bundle the app reads at startup
data/search_index.rds     per-site medians for Search
data/codebook.csv         column and analyte dictionary shipped with the exports
data/annual_signals.rds   yearly conductance and DOC per site and water year (the climate card, the Atlas feed)
data/climate_aquatic.rds  Daymet weather at each aquatic sampling point (shared climate layer)
data/driver_priors.csv    the suite's stated climate drivers (shared climate layer)
data/aquatic_settings.csv each site's coordinates and setting, for the layer's test (shared climate layer)
R/climate.R               the shared climate layer: settings, stated drivers, the test and the card lines
manifest.json             what Connect Cloud deploys (runtime files and the package lock)
config/                   the reviewed package lock and the NEON change-log watch list
scripts/                  fetch, bundle, manifest, unit-contract, smoke and review scripts
tests/                    fixture and contract tests (CI runs every file)
docs/                     landing cover (GitHub Pages), handoff log, project status, reviews
assets/                   README screenshots
legacy/                   the original 2021 shinydashboard app and its data files
.github/workflows/        check, live and the monthly refresh
ci/                       what the check and live workflows run (see ci/README.md)
DEPLOY.md                 deploy and refresh runbook
```

## The rest of the suite

The ten NEON explorers from Desert Data Labs. Each covers one NEON product, except the Atlas,
which compares responses across products.

| App | NEON product | Live app | Cover |
| --- | --- | --- | --- |
| NEON Cross-Product Response Atlas | across products | [app](https://019ee1cf-a484-44eb-a181-cd495df24b3b.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Driver-Cascade/) |
| Small Mammal Tracker | DP1.10072.001 | [app](https://019ec337-7100-317e-5052-c3bf32ffcb79.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Small-Mammal-Tracker-App/) |
| Plant Diversity Explorer | DP1.10058.001 | [app](https://019ee109-30ae-006e-cb3b-143afeac57e3.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Plant-Diversity/) |
| Breeding Bird Explorer | DP1.10003.001 | [app](https://019ee116-75d9-5940-8ccd-9b8c7afabce4.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Breeding-Birds/) |
| Plant Phenology Explorer | DP1.10055.001 | [app](https://019ee118-bf17-1622-bd5d-e59cab3b36a7.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Plant-Phenology-Explorer/) |
| Vegetation Structure Explorer | DP1.10098.001 | [app](https://019ee110-8fd3-abae-aee3-02ea8e4274c8.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Vegetation-Structure-Explorer/) |
| Ground Beetle Tracker | DP1.10022.001 | [app](https://019ec8ff-2a4b-e0e9-871d-07a047a571d3.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Ground-Beetle-Tracker/) |
| Water Chemistry Analyte Viewer (this app) | DP1.20093.001 | [app](https://019ebf59-b2ff-a20a-cb35-6d227ca6261a.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/) |
| Mosquito Pulse | DP1.10043.001 | [app](https://019ef0b1-0099-c999-1edc-4d47826044cc.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Mosquito-Pulse/) |
| My Little Inverts | DP1.20120.001 | [app](https://019ef4fb-c6c4-7ddf-2667-7e1021b2ef10.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-My-Little-Inverts/) |

## Credits

Original app and concept: **Timothy Gilbert** (2021; that version is kept in [`legacy/`](legacy/)).
Built by **Desert Data Labs**, Tucson, AZ: desertdatalabs@gmail.com ·
[desertdatalabs.com](https://desertdatalabs.com).

Data from the National Ecological Observatory Network (NEON), a program of the U.S. National
Science Foundation operated by Battelle. Not affiliated with NEON, Battelle, or the NSF.

## License

The code in this repository is released under the [MIT License](LICENSE): use it, change it and share it, and keep the copyright and license notice with any copy. Copyright (c) 2026 Desert Data Labs LLC.

The NEON data shown here is not covered by that license. It belongs to the National Ecological Observatory Network and is used under [NEON's data policy](https://www.neonscience.org/data-samples/data-policies-citation), which asks that you cite the data product and release you use.
