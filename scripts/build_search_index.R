# ===========================================================================
# build_search_index.R — precompute the small, bundled "Search the network"
# index from the COMMITTED bundle (data/neon_swc.rds). NO live fetch.
#
#   Rscript scripts/build_search_index.R
#
# Writes data/search_index.rds and refreshes data/codebook.csv from the same
# fail-closed runtime view. The tiny index loads once at boot and filters in
# memory, so search is instant and the app keeps its fast bundled load.
#
# This is an ANALYTE app (no taxa). The index holds, for every (analyte, site)
# pair, the app's honest per-site summary — mean / median / n / below-detection
# share / first & last year — computed on the SAME plausibility-gated long frame
# the app's map mean and stats tabs read from (helpers.R: plausibility_ceilings
# + is_plausible). That way a threshold query returns exactly the sites the rest
# of the app would, with no live recompute.
# ===========================================================================
suppressWarnings(suppressMessages({
  library(dplyr); library(tidyr)
}))

root <- tryCatch(dirname(dirname(normalizePath(sub("^--file=", "",
  grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))), error = function(e) NA)
if (is.na(root) || !nzchar(root)) root <- getwd()
# tolerate being run from scripts/ or repo root
if (!file.exists(file.path(root, "data", "neon_swc.rds")) &&
    file.exists(file.path(getwd(), "data", "neon_swc.rds"))) root <- getwd()
setwd(root)

source("helpers.R")   # canonical_units, plausibility_ceilings, ceiling_map,
                      # is_plausible, analyte_display, pretty_unit, ANALYTE_TBL
source(file.path("scripts", "build_swc_bundle.R")) # write_codebook()

D <- readRDS("data/neon_swc.rds")
D <- apply_runtime_water_unit_contract(D)
write_codebook(D, file.path("data", "codebook.csv"))
L <- D$swc_long

## ---- Apply the EXACT app-load gates so the index agrees with the app -------
CANON_MAP <- canonical_units(L)
CEIL_TBL  <- plausibility_ceilings(L)
CEIL_MAP  <- ceiling_map(CEIL_TBL)

L$units       <- unname(CANON_MAP[L$analyte]) %|na|% L$units
L$implausible <- !is_plausible(L$value, L$analyte, CEIL_MAP, site = L$site)

# The gated frame the stats read from. Blank-concentration non-detects (value
# NA, belowDetection 1) stay in it so n and pct_below count them.
Lg <- L |> filter(!implausible)

## ---- Per-(analyte, site) honest summary ------------------------------------
# below_detection share is reported (not used to drop rows) so a threshold over a
# heavily-censored analyte stays auditable. n is the gated sample count including
# NA-valued non-detects; mean/median/min/max use finite values only. Keep this in
# lock-step with scripts/verify_refresh_candidate.R, which re-derives it.
#
# Effort audit 2026-12 (D1, D4). For an analyte whose SAMPLING_NOTES row sets
# median_after (the July 2019 nutrient method change), the *_post columns
# describe the samples from that date on: median_post, mean_post, n_post,
# pct_below_post and year_min_post (NA for every other analyte). median_mb is the
# site median the app shows: the median of the 12 monthly medians (each calendar
# month weighted equally, because NEON times about half of stream samples to
# flow events), over the post-change samples where median_after applies and over
# every sample otherwise. The plain sample median stays in `median`.
finite_or_na <- function(x, f) {
  x <- x[is.finite(x)]
  if (length(x)) f(x) else NA_real_
}
era_tbl <- tibble(analyte = sort(unique(as.character(Lg$analyte))))
era_tbl$era_start <- median_era_start(era_tbl$analyte)
per_site <- Lg |>
  left_join(era_tbl, by = "analyte") |>
  mutate(year = as.integer(format(collectDate, "%Y")),
         in_era = is.na(era_start) | collectDate >= era_start) |>
  group_by(analyte, site) |>
  summarise(
    .groups   = "drop",
    has_era   = !is.na(era_start[1]),
    median_mb = mb_median(value[in_era], belowDetection[in_era], collectDate[in_era]),
    median_post = if (has_era) nd_median(value[in_era], belowDetection[in_era]) else NA_real_,
    mean_post = if (has_era) finite_or_na(value[in_era], base::mean) else NA_real_,
    n_post    = if (has_era) sum(in_era) else NA_integer_,
    pct_below_post = if (has_era && any(in_era))
      sum(belowDetection[in_era] == 1, na.rm = TRUE) / sum(in_era) else NA_real_,
    year_min_post = if (has_era && any(in_era))
      base::min(year[in_era]) else NA_integer_,
    n         = dplyr::n(),
    mean      = finite_or_na(value, base::mean),
    median    = nd_median(value, belowDetection),
    min       = finite_or_na(value, base::min),
    max       = finite_or_na(value, base::max),
    n_below   = sum(belowDetection == 1, na.rm = TRUE),
    year_min  = suppressWarnings(base::min(year, na.rm = TRUE)),
    year_max  = suppressWarnings(base::max(year, na.rm = TRUE))
  ) |>
  select(analyte, site, n, mean, median, min, max, n_below, year_min, year_max,
         median_mb, median_post, mean_post, n_post, pct_below_post, year_min_post) |>
  mutate(pct_below = ifelse(n > 0, n_below / n, NA_real_)) |>
  # join site display + analyte display/unit so the app renders without lookups
  left_join(D$sites_meta |> select(site, siteName, state, domain), by = "site") |>
  mutate(
    display = analyte_display(analyte),
    units   = unname(CANON_MAP[analyte]) %|na|% NA_character_,
    pretty  = pretty_unit(units, analyte)
  ) |>
  arrange(analyte, desc(mean))

## ---- The analyte catalogue (for the picker + units in the UI) --------------
analytes <- per_site |>
  group_by(analyte) |>
  summarise(
    .groups = "drop",
    display = first(display),
    units   = first(units),
    pretty  = first(pretty),
    n_sites = dplyr::n_distinct(site),
    n_obs   = sum(n),
    vmin    = min(min, na.rm = TRUE),
    vmax    = max(max, na.rm = TRUE)
  ) |>
  arrange(desc(n_obs))

idx <- list(
  per_site  = per_site,
  analytes  = analytes,
  n_sites   = dplyr::n_distinct(per_site$site),
  built     = list(
    # Derive provenance from the immutable source bundle. A wall-clock stamp
    # made skip-download refreshes manufacture new index bytes even when the
    # underlying observations had not changed.
    when    = D$built$when %||% D$built$data_through %||% NA_character_,
    product = D$built$product %||% "DP1.20093.001",
    source  = "data/neon_swc.rds (committed bundle; plausibility-gated)",
    runtime_unit_policy = D$built$runtime_unit_policy,
    n_runtime_unit_rows_excluded = D$built$n_runtime_unit_rows_excluded,
    n_runtime_unit_source_rows_excluded =
      D$built$n_runtime_unit_source_rows_excluded,
    n_runtime_unit_labels_rewritten =
      D$built$n_runtime_unit_labels_rewritten,
    runtime_unit_exclusion_sha256 = water_unit_receipt_sha256(
      attr(D, "runtime_unit_exclusions")
    )
  )
)

saveRDS(idx, "data/search_index.rds", compress = "xz")

sz <- file.info("data/search_index.rds")$size
cat(sprintf("search_index.rds written: %s  |  %d (analyte,site) rows  |  %d analytes  |  %d sites\n",
            format(structure(sz, class = "object_size"), units = "auto"),
            nrow(per_site), nrow(analytes), idx$n_sites))
