# Verify a proposed surface-water-chemistry release. The one required argument
# is an independently extracted base/main bundle; it makes the validator enforce
# non-shrink, date, roster, and legacy-byte behavior without trusting producer
# state.

fail <- function(...) stop(sprintf(...), call. = FALSE)
need <- function(ok, ...) if (!isTRUE(ok)) fail(...)
show_set <- function(x) if (length(x)) paste(x, collapse = ", ") else "<none>"
scalar_integer <- function(x) {
  is.integer(x) && length(x) == 1L && !is.na(x)
}
scalar_logical <- function(x) {
  is.logical(x) && length(x) == 1L && !is.na(x)
}
scalar_character <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

# ---- Independent oracles (base R only) -------------------------------------
# Each one recomputes a fact straight from the candidate rows and never calls
# the producer rule it checks. tests/test_candidate_oracles.R loads these
# functions by name from this file.

# (a) Fe/Mn unit mislabel. NEON change log 2026-04-21: USGS_NWQA reported Fe
# and Mn at six sites in micrograms labelled mg/L until mid-2016, which puts
# the pre-2017 median 1e3 to 6e3 times the later one (every other site and
# the quarantined view stay under 15). Fails each site-analyte with at least
# min_n finite values on both sides whose before/after median ratio reaches
# max_ratio.
water_oracle_fe_mn <- function(site, analyte, collectDate, value,
                               sites = c("ARIK", "BARC", "PRLA", "PRPO",
                                         "REDB", "SUGG"),
                               analytes = c("Fe", "Mn"),
                               cut = as.Date("2017-01-01"), min_n = 3L,
                               max_ratio = 100) {
  site <- as.character(site); analyte <- as.character(analyte)
  collectDate <- as.Date(collectDate); value <- as.numeric(value)
  out <- data.frame(site = character(), analyte = character(),
                    ratio = numeric(), stringsAsFactors = FALSE)
  for (s in sites) for (a in analytes) {
    hit <- site == s & analyte == a & is.finite(value) & !is.na(collectDate)
    before <- value[hit & collectDate < cut]
    after <- value[hit & collectDate >= cut]
    if (length(before) < min_n || length(after) < min_n) next
    mb <- stats::median(before); ma <- stats::median(after)
    if (mb > 0 && !(mb < max_ratio * ma)) {
      out <- rbind(out, data.frame(site = s, analyte = a, ratio = mb / ma,
                                   stringsAsFactors = FALSE))
    }
  }
  out
}

# (b) Halide row parity, v5 bundles only. Br and F are reported on the same
# anion run as Cl; before 2022 the yearly Br/Cl and F/Cl collapsed-row ratios
# sit at 0.93 to 1.03 in every year with >= 100 Cl rows (committed v4 bundle,
# measured 2026-10-26). Since 2022 NEON reports a non-detect as a blank
# concentration; a producer that drops those rows again shows Br/Cl at 0.33 to
# 0.65. Fails each year >= from_year with >= min_cl Cl rows where a numerator's
# ratio is below floor.
WATER_ORACLE_HALIDE_FLOOR <- 0.85
water_oracle_halide_parity <- function(analyte, collectDate,
                                       numerators = c("Br", "F"),
                                       from_year = 2022L, min_cl = 100L,
                                       floor = WATER_ORACLE_HALIDE_FLOOR) {
  analyte <- as.character(analyte)
  year <- as.integer(format(as.Date(collectDate), "%Y"))
  out <- data.frame(year = integer(), analyte = character(),
                    ratio = numeric(), stringsAsFactors = FALSE)
  years <- sort(unique(year[!is.na(year) & year >= from_year]))
  for (y in years) {
    n_cl <- sum(analyte == "Cl" & year %in% y)
    if (n_cl < min_cl) next
    for (a in numerators) {
      ratio <- sum(analyte == a & year %in% y) / n_cl
      if (ratio < floor) {
        out <- rbind(out, data.frame(year = y, analyte = a, ratio = ratio,
                                     stringsAsFactors = FALSE))
      }
    }
  }
  out
}

water_oracle_text <- function(x) {
  paste(apply(x, 1L, function(r) paste(trimws(r), collapse = " ")),
        collapse = "; ")
}

source(file.path("scripts", "water_unit_contract.R"))
source(file.path("scripts", "runtime_manifest_files.R"))

args <- commandArgs(trailingOnly = TRUE)
need(length(args) == 1L && nzchar(args[[1]]) &&
       !startsWith(args[[1]], "--"),
     paste0(
       "Usage: verify_refresh_candidate.R <trusted-base-bundle.rds>; ",
       "unknown flags and extra positional arguments are forbidden."
     ))
baseline_path <- args[[1]]

# The runtime allowlist is owned by scripts/runtime_manifest_files.R.
required_paths <- c(WATER_RUNTIME_FILES, "manifest.json")
missing_paths <- required_paths[!file.exists(required_paths)]
need(!length(missing_paths), "Missing required candidate path(s): %s",
     paste(missing_paths, collapse = ", "))

expected_sites <- sort(c(
  "ARIK", "BARC", "BIGC", "BLDE", "BLUE", "BLWA", "CARI", "COMO", "CRAM",
  "CUPE", "FLNT", "GUIL", "HOPB", "KING", "LECO", "LEWI", "LIRO", "MART",
  "MAYF", "MCDI", "MCRA", "OKSR", "POSE", "PRIN", "PRLA", "PRPO", "REDB",
  "SUGG", "SYCA", "TECR", "TOMB", "TOOK", "WALK", "WLOU"
))

bundle <- tryCatch(readRDS("data/neon_swc.rds"), error = function(e) fail(
  "Cannot read data/neon_swc.rds: %s", conditionMessage(e)
))
need(identical(names(bundle), c("swc_long", "swc_wide", "sites_meta",
                                "analyte_meta", "built")),
     "Bundle top-level schema changed.")
need(is.data.frame(bundle$swc_long) && nrow(bundle$swc_long) > 0,
     "swc_long is empty or invalid.")
need(all(c("site", "collectDate", "analyte", "value", "belowDetection",
           "units", "source") %in% names(bundle$swc_long)),
     "swc_long is missing required columns.")
need(is.data.frame(bundle$sites_meta) && is.data.frame(bundle$analyte_meta),
     "Bundle metadata tables are invalid.")

site_roster <- sort(unique(as.character(bundle$sites_meta$site)))
observation_sites <- sort(unique(as.character(bundle$swc_long$site)))
need(identical(site_roster, expected_sites),
     "Candidate site roster is not the canonical 34-site contract.")
need(identical(observation_sites, expected_sites),
     "Observation table does not cover the canonical 34-site contract.")
need(!anyNA(bundle$swc_long$site) && !anyNA(bundle$swc_long$analyte),
     "Observation identity contains missing site or analyte values.")
candidate_analytes <- sort(unique(as.character(bundle$swc_long$analyte)))
need(length(candidate_analytes) > 0L && !anyNA(candidate_analytes) &&
       all(nzchar(candidate_analytes)),
     "Candidate analyte roster is empty or malformed.")
need(is.integer(bundle$swc_long$belowDetection) &&
       !anyNA(bundle$swc_long$belowDetection) &&
       all(bundle$swc_long$belowDetection %in% c(0L, 1L)),
     "Observation belowDetection values must be exact 0L/1L integers.")
need(is.list(bundle$built), "Bundle build receipt is missing.")
need(scalar_integer(bundle$built$n_obs) &&
       identical(bundle$built$n_obs, as.integer(nrow(bundle$swc_long))),
     "Build receipt n_obs must be an exact integer matching swc_long.")
need(scalar_integer(bundle$built$n_sites) &&
       identical(bundle$built$n_sites, as.integer(length(expected_sites))) &&
       identical(bundle$built$n_sites,
                 as.integer(length(observation_sites))),
     "Build receipt n_sites must be the exact integer 34 and match swc_long.")
need(scalar_integer(bundle$built$n_analytes) &&
       identical(bundle$built$n_analytes,
                 as.integer(length(candidate_analytes))),
     "Build receipt n_analytes must be an exact integer matching swc_long.")
need(scalar_integer(bundle$built$n_below) &&
       identical(bundle$built$n_below,
                 as.integer(sum(bundle$swc_long$belowDetection))),
     "Build receipt n_below must be an exact integer matching swc_long.")
need(scalar_logical(bundle$built$partial) &&
       identical(bundle$built$partial, FALSE),
     "Candidate build receipt partial must be the exact logical FALSE.")
need(identical(bundle$built$product, "DP1.20093.001"),
     "Unexpected NEON product in build receipt.")
need(scalar_character(bundle$built$when) &&
       grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$",
             bundle$built$when),
     "Build receipt when is missing or malformed.")
built_data_through <- suppressWarnings(tryCatch(
  as.Date(bundle$built$data_through), error = function(e) as.Date(NA)
))
need(scalar_character(bundle$built$data_through) &&
       length(built_data_through) == 1L && !is.na(built_data_through),
     "Build receipt data_through is missing or malformed.")

analyte_meta_required <- c(
  "analyte", "units", "n", "n_sites", "n_below", "source"
)
need(all(analyte_meta_required %in% names(bundle$analyte_meta)),
     "analyte_meta is missing required columns.")
meta_analytes <- as.character(bundle$analyte_meta$analyte)
need(nrow(bundle$analyte_meta) == length(candidate_analytes) &&
       !anyNA(meta_analytes) && !anyDuplicated(meta_analytes) &&
       identical(sort(meta_analytes), candidate_analytes),
     "analyte_meta roster disagrees with swc_long.")
need(is.integer(bundle$analyte_meta$n) &&
       is.integer(bundle$analyte_meta$n_sites) &&
       is.integer(bundle$analyte_meta$n_below) &&
       !anyNA(bundle$analyte_meta$n) &&
       !anyNA(bundle$analyte_meta$n_sites) &&
       !anyNA(bundle$analyte_meta$n_below) &&
       all(bundle$analyte_meta$n > 0L) &&
       all(bundle$analyte_meta$n_sites > 0L) &&
       all(bundle$analyte_meta$n_below >= 0L) &&
       all(bundle$analyte_meta$n_below <= bundle$analyte_meta$n),
     "analyte_meta counts must be exact bounded integers.")
observation_rows <- split(
  seq_len(nrow(bundle$swc_long)), as.character(bundle$swc_long$analyte)
)
meta <- bundle$analyte_meta[
  match(candidate_analytes, meta_analytes), , drop = FALSE
]
expected_meta_n <- vapply(observation_rows[candidate_analytes], length,
                          integer(1))
expected_meta_sites <- vapply(
  observation_rows[candidate_analytes],
  function(i) length(unique(as.character(bundle$swc_long$site[i]))),
  integer(1)
)
expected_meta_below <- vapply(
  observation_rows[candidate_analytes],
  function(i) sum(bundle$swc_long$belowDetection[i]), integer(1)
)
expected_meta_units <- vapply(
  observation_rows[candidate_analytes],
  function(i) as.character(bundle$swc_long$units[i])[[1]], character(1)
)
expected_meta_source <- vapply(
  observation_rows[candidate_analytes],
  function(i) {
    source_values <- unique(as.character(bundle$swc_long$source[i]))
    if (length(source_values) != 1L || is.na(source_values) ||
        !nzchar(source_values)) return(NA_character_)
    source_values
  }, character(1)
)
need(identical(unname(meta$n), unname(expected_meta_n)) &&
       identical(unname(meta$n_sites), unname(expected_meta_sites)) &&
       identical(unname(meta$n_below), unname(expected_meta_below)),
     "analyte_meta counts disagree with swc_long.")
need(identical(as.character(meta$units), unname(expected_meta_units)),
     "analyte_meta units disagree with swc_long provenance.")
need(!anyNA(expected_meta_source) &&
       identical(as.character(meta$source), unname(expected_meta_source)),
     "analyte_meta source provenance disagrees with swc_long.")

baseline <- tryCatch(readRDS(baseline_path), error = function(e) fail(
  "Cannot read trusted validation baseline: %s", conditionMessage(e)
))
need(is.list(baseline) && is.data.frame(baseline$swc_long) &&
       is.data.frame(baseline$sites_meta) && is.list(baseline$built),
     "Trusted validation baseline schema is invalid.")
baseline_sites <- sort(unique(as.character(baseline$sites_meta$site)))
need(identical(site_roster, baseline_sites),
     "Candidate site roster differs from the trusted base/main bundle.")
baseline_analytes <- sort(unique(as.character(baseline$swc_long$analyte)))
need(identical(candidate_analytes, baseline_analytes),
     "Candidate analyte roster differs from the trusted base/main bundle.")
need(identical(candidate_analytes,
               sort(names(WATER_ESTABLISHED_UNIT_TARGETS))),
     "Candidate analyte roster differs from the established 34-analyte contract.")
need(nrow(bundle$swc_long) >= nrow(baseline$swc_long),
     "Candidate observation table shrank from %d to %d rows.",
     nrow(baseline$swc_long), nrow(bundle$swc_long))
old_through <- as.Date(baseline$built$data_through)
new_through <- as.Date(bundle$built$data_through)
need(!is.na(old_through) && !is.na(new_through) && new_through >= old_through,
     "Candidate data-through date regressed.")

if (!requireNamespace("digest", quietly = TRUE)) {
  fail("digest is required to verify candidate and unit-receipt SHA-256 values.")
}
runtime_result <- tryCatch(
  canonicalize_runtime_water_units(bundle$swc_long),
  error = function(e) fail(
    "Candidate cannot produce the fail-closed runtime view: %s",
    conditionMessage(e)
  )
)
runtime_long <- runtime_result$data

receipt_fields_present <- WATER_UNIT_RECEIPT_FIELDS %in% names(bundle$built)
v5_policy <- all(receipt_fields_present) &&
  identical(bundle$built$unit_policy, WATER_UNIT_POLICY)

fe_mn_failures <- water_oracle_fe_mn(
  runtime_long$site, runtime_long$analyte, runtime_long$collectDate,
  runtime_long$value
)
need(!nrow(fe_mn_failures),
     paste0(
       "Fe/Mn oracle: the pre-2017 median is at least 100 times the later ",
       "one (a micrograms-as-mg/L mislabel survived): %s."
     ), water_oracle_text(fe_mn_failures))
if (v5_policy) {
  halide_failures <- water_oracle_halide_parity(
    bundle$swc_long$analyte, bundle$swc_long$collectDate
  )
  need(!nrow(halide_failures),
       paste0(
         "Halide oracle: Br or F rows fell below %.2f of Cl rows in a year ",
         "since 2022 (blank-concentration non-detects dropped?): %s."
       ), WATER_ORACLE_HALIDE_FLOOR, water_oracle_text(halide_failures))
}

# v5 producer columns and the release summary, recounted from swc_long.
if (v5_policy) {
  need(all(c("partialBelow", "release") %in% names(bundle$swc_long)),
       "v5 candidate swc_long lacks partialBelow or release.")
  pb <- bundle$swc_long$partialBelow
  need(is.integer(pb) && !anyNA(pb) && all(pb %in% c(0L, 1L)) &&
         !any(pb == 1L & bundle$swc_long$belowDetection == 1L) &&
         !any(pb == 1L & bundle$swc_long$n_reps < 2L),
       "v5 candidate partialBelow must be exact 0L/1L, never with belowDetection or one replicate.")
  need(is.character(bundle$swc_long$release),
       "v5 candidate release column must be character.")
}
row_release <- if ("release" %in% names(bundle$swc_long)) {
  as.character(bundle$swc_long$release)
} else {
  rep(NA_character_, nrow(bundle$swc_long))
}
recorded_release <- !is.na(row_release)
need(all(grepl("^RELEASE-[0-9]{4}$", row_release[recorded_release]) |
           row_release[recorded_release] == "PROVISIONAL"),
     "Candidate carries an unrecognized NEON release tag: %s.",
     show_set(unique(row_release[recorded_release &
                                   !grepl("^RELEASE-[0-9]{4}$", row_release) &
                                   row_release != "PROVISIONAL"])))
has_release_summary <- "neon_releases" %in% names(bundle$built)
need(identical(has_release_summary,
               "provisional_from" %in% names(bundle$built)),
     "Candidate carries only one of neon_releases and provisional_from.")
if (has_release_summary) {
  tags <- sort(unique(row_release[recorded_release]), method = "radix")
  expected_releases <- data.frame(
    release = tags,
    n = vapply(tags, function(t) sum(row_release %in% t), integer(1),
               USE.NAMES = FALSE),
    first = vapply(tags, function(t) format(min(
      bundle$swc_long$collectDate[row_release %in% t]), "%Y-%m-%d"),
      character(1), USE.NAMES = FALSE),
    last = vapply(tags, function(t) format(max(
      bundle$swc_long$collectDate[row_release %in% t]), "%Y-%m-%d"),
      character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
  observed_releases <- bundle$built$neon_releases
  if (is.data.frame(observed_releases)) rownames(observed_releases) <- NULL
  need(is.data.frame(observed_releases) &&
         identical(observed_releases, expected_releases),
       "Candidate neon_releases disagrees with a recount of swc_long release tags.")
  provisional_dates <- bundle$swc_long$collectDate[row_release %in% "PROVISIONAL"]
  expected_provisional <- if (length(provisional_dates)) {
    format(min(provisional_dates), "%Y-%m-%d")
  } else {
    NA_character_
  }
  need(identical(bundle$built$provisional_from, expected_provisional),
       "Candidate provisional_from disagrees with the first PROVISIONAL row.")
} else {
  need(!any(recorded_release),
       "Candidate rows carry release tags but the build has no neon_releases summary.")
}

# Rebuild the deterministic search tables from the effective runtime rows, not
# from any producer receipt. The verifier deliberately repeats the builder's
# aggregation here so every statistic, label, metadata field, and ordering key
# is checked against the same plausibility boundary the application reads.
search_packages <- c("dplyr", "tidyr", "tibble")
missing_search_packages <- search_packages[!vapply(
  search_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1)
)]
need(!length(missing_search_packages),
     "Search-index verification requires package(s): %s.",
     show_set(missing_search_packages))
helper_env <- new.env(parent = globalenv())
tryCatch(
  sys.source("helpers.R", envir = helper_env),
  error = function(e) fail(
    "Cannot load the current runtime plausibility logic: %s",
    conditionMessage(e)
  )
)
runtime_canonical_map <- helper_env$canonical_units(runtime_long)
runtime_ceiling_map <- helper_env$ceiling_map(
  helper_env$plausibility_ceilings(runtime_long)
)
expected_search_long <- runtime_long
expected_search_long$units <- unname(
  runtime_canonical_map[expected_search_long$analyte]
)
expected_search_long$implausible <- !helper_env$is_plausible(
  expected_search_long$value, expected_search_long$analyte,
  runtime_ceiling_map, site = expected_search_long$site
)
# n and n_below count every gated row, including blank-concentration
# non-detects (value NA); the location statistics use finite values only. Keep
# this in lock-step with scripts/build_search_index.R.
finite_or_na <- function(x, f) {
  x <- x[is.finite(x)]
  if (length(x)) f(x) else NA_real_
}
expected_search_gated <- expected_search_long |>
  dplyr::filter(!implausible)
# The era-restricted (*_post) and month-balanced (median_mb) columns follow the
# SAMPLING_NOTES median_after rows in helpers.R (effort audit 2026-12, D1 and D4).
expected_era_tbl <- tibble::tibble(
  analyte = sort(unique(as.character(expected_search_gated$analyte)))
)
expected_era_tbl$era_start <- helper_env$median_era_start(expected_era_tbl$analyte)
expected_per_site <- expected_search_gated |>
  dplyr::left_join(expected_era_tbl, by = "analyte") |>
  dplyr::mutate(year = as.integer(format(collectDate, "%Y")),
                in_era = is.na(era_start) | collectDate >= era_start) |>
  dplyr::group_by(analyte, site) |>
  dplyr::summarise(
    .groups = "drop",
    has_era = !is.na(era_start[1]),
    median_mb = helper_env$mb_median(value[in_era], belowDetection[in_era],
                                     collectDate[in_era]),
    median_post = if (has_era) helper_env$nd_median(
      value[in_era], belowDetection[in_era]) else NA_real_,
    mean_post = if (has_era) finite_or_na(value[in_era], base::mean) else NA_real_,
    n_post = if (has_era) sum(in_era) else NA_integer_,
    pct_below_post = if (has_era && any(in_era))
      sum(belowDetection[in_era] == 1, na.rm = TRUE) / sum(in_era) else NA_real_,
    year_min_post = if (has_era && any(in_era))
      base::min(year[in_era]) else NA_integer_,
    n = dplyr::n(),
    mean = finite_or_na(value, base::mean),
    median = helper_env$nd_median(value, belowDetection),
    min = finite_or_na(value, base::min),
    max = finite_or_na(value, base::max),
    n_below = sum(belowDetection == 1, na.rm = TRUE),
    year_min = suppressWarnings(base::min(year, na.rm = TRUE)),
    year_max = suppressWarnings(base::max(year, na.rm = TRUE))
  ) |>
  dplyr::select(analyte, site, n, mean, median, min, max, n_below, year_min,
                year_max, median_mb, median_post, mean_post, n_post,
                pct_below_post, year_min_post) |>
  dplyr::mutate(pct_below = ifelse(n > 0, n_below / n, NA_real_)) |>
  dplyr::left_join(
    bundle$sites_meta |>
      dplyr::select(site, siteName, state, domain),
    by = "site"
  ) |>
  dplyr::mutate(
    display = helper_env$analyte_display(analyte),
    units = unname(runtime_canonical_map[analyte]),
    pretty = helper_env$pretty_unit(units, analyte)
  ) |>
  dplyr::arrange(analyte, dplyr::desc(mean))
expected_index_analytes <- expected_per_site |>
  dplyr::group_by(analyte) |>
  dplyr::summarise(
    .groups = "drop",
    display = dplyr::first(display),
    units = dplyr::first(units),
    pretty = dplyr::first(pretty),
    n_sites = dplyr::n_distinct(site),
    n_obs = sum(n),
    vmin = min(min, na.rm = TRUE),
    vmax = max(max, na.rm = TRUE)
  ) |>
  dplyr::arrange(dplyr::desc(n_obs))

index <- tryCatch(readRDS("data/search_index.rds"), error = function(e) fail(
  "Cannot read data/search_index.rds: %s", conditionMessage(e)
))
need(is.list(index) && is.data.frame(index$per_site) &&
       is.data.frame(index$analytes), "Search index schema is invalid.")
need(all(c("site", "analyte", "n", "n_below", "units") %in%
           names(index$per_site)) &&
       all(c("analyte", "n_sites", "n_obs", "units") %in%
             names(index$analytes)),
     "Search index count columns are missing.")
need(!anyDuplicated(index$per_site[c("analyte", "site")]),
     "Search index has duplicate analyte/site rows.")
need(is.integer(index$per_site$n) &&
       is.integer(index$per_site$n_below) &&
       !anyNA(index$per_site$n) && !anyNA(index$per_site$n_below) &&
       all(index$per_site$n > 0L) &&
       all(index$per_site$n_below >= 0L) &&
       all(index$per_site$n_below <= index$per_site$n),
     "Search index per-site counts must be exact bounded integers.")
index_analytes <- as.character(index$analytes$analyte)
need(!anyNA(index_analytes) && !anyDuplicated(index_analytes) &&
       all(nzchar(index_analytes)),
     "Search index analyte identities are malformed.")
need(is.integer(index$analytes$n_sites) &&
       is.integer(index$analytes$n_obs) &&
       !anyNA(index$analytes$n_sites) &&
       !anyNA(index$analytes$n_obs) &&
       all(index$analytes$n_sites > 0L) &&
       all(index$analytes$n_obs > 0L),
     "Search index analyte counts must be exact positive integers.")
need(identical(sort(unique(as.character(index$per_site$site))), expected_sites),
     "Search index site roster is incomplete.")
need(identical(sort(unique(as.character(index$per_site$analyte))),
               sort(unique(as.character(bundle$swc_long$analyte)))),
     "Search index analyte roster disagrees with the source bundle.")
need(identical(sort(index_analytes), candidate_analytes),
     "Search index analyte catalogue disagrees with the source bundle.")
index_target_units <- unname(WATER_ESTABLISHED_UNIT_TARGETS[
  as.character(index$per_site$analyte)
])
catalogue_target_units <- unname(WATER_ESTABLISHED_UNIT_TARGETS[
  index_analytes
])
need(identical(as.character(index$per_site$units), index_target_units) &&
       identical(as.character(index$analytes$units),
                 catalogue_target_units),
     "Search index units differ from the established runtime targets.")
runtime_key <- paste(runtime_long$analyte, runtime_long$site, sep = "\r")
runtime_group_n <- table(runtime_key)
index_key <- paste(index$per_site$analyte, index$per_site$site, sep = "\r")
available_n <- as.integer(runtime_group_n[index_key])
need(!anyNA(available_n) && all(index$per_site$n <= available_n) &&
       all(index$per_site$n_below <= available_n),
     "Search index counts exceed the fail-closed runtime source view.")
index_rows <- split(
  seq_len(nrow(index$per_site)), as.character(index$per_site$analyte)
)
expected_index_sites <- vapply(
  index_rows[index_analytes],
  function(i) length(unique(as.character(index$per_site$site[i]))),
  integer(1)
)
expected_index_obs <- vapply(
  index_rows[index_analytes],
  function(i) sum(index$per_site$n[i]), integer(1)
)
need(identical(unname(index$analytes$n_sites),
               unname(expected_index_sites)) &&
       identical(unname(index$analytes$n_obs), unname(expected_index_obs)),
     "Search index analyte counts disagree with per-site rows.")
need(scalar_integer(index$n_sites) &&
       identical(index$n_sites, as.integer(length(expected_sites))) &&
       identical(index$n_sites, as.integer(length(unique(index$per_site$site)))),
     "Search index n_sites must be the exact integer 34 and match per-site rows.")
need(is.list(index$built) && scalar_character(index$built$when) &&
       identical(index$built$when, bundle$built$when),
     "Search index provenance is not derived from the source bundle.")
need(identical(index$built$product, bundle$built$product) &&
       identical(index$built$source,
                 "data/neon_swc.rds (committed bundle; plausibility-gated)"),
     "Search index product/source provenance changed.")
need(identical(index$built$runtime_unit_policy, WATER_UNIT_POLICY) &&
       identical(index$built$n_runtime_unit_rows_excluded,
                 runtime_result$n_collapsed_rows_excluded) &&
       identical(index$built$n_runtime_unit_source_rows_excluded,
                 runtime_result$n_source_rows_excluded) &&
       identical(index$built$n_runtime_unit_labels_rewritten,
                 runtime_result$n_missing_labels_rewritten) &&
       identical(index$built$runtime_unit_exclusion_sha256,
                 water_unit_receipt_sha256(runtime_result$excluded)),
     "Search index runtime-unit receipt disagrees with the source bundle.")
# The per-site table is compared by content: every non-numeric column, the NA
# positions and the integer columns must be identical; doubles must agree within
# 1e-9 of their size. R averages in long double on Linux x86 and in double on
# Apple silicon, so an index built on a Mac differs from a Linux recomputation
# in the last digits (up to 2e-11 on a mean) with nothing wrong, and an exact
# test could only be met by files built in CI.
same_per_site <- function(a, b, tol = 1e-9) {
  if (!is.data.frame(a) || !is.data.frame(b) || !identical(dim(a), dim(b)) ||
      !identical(names(a), names(b)) || !identical(class(a), class(b))) return(FALSE)
  for (n in names(a)) {
    x <- a[[n]]; y <- b[[n]]
    if (is.double(x) && is.double(y) && !inherits(x, "Date") && !inherits(x, "POSIXct")) {
      if (!identical(is.na(x), is.na(y)) || !identical(attributes(x), attributes(y))) return(FALSE)
      ok <- !is.na(x)
      if (any(ok) && any(abs(x[ok] - y[ok]) > tol * pmax(1, abs(y[ok])))) return(FALSE)
    } else if (!identical(x, y)) return(FALSE)
  }
  TRUE
}
need(same_per_site(index$per_site, expected_per_site),
     paste0(
       "Search index per-site rows differ from independent recomputation ",
       "of values, statistics, years, metadata, labels, units, or ordering."
     ))
need(identical(index$analytes, expected_index_analytes),
     paste0(
       "Search index analyte catalogue differs from independent recomputation ",
       "of labels, units, counts, ranges, or ordering."
     ))

# Receipt fields are atomic: a candidate carries all of the current contract or
# none of it. Receipt-free bytes are accepted only for the exact known legacy
# bundle, and only when those bytes also equal the independently extracted
# trusted base/main bundle.
receipt_present <- WATER_UNIT_RECEIPT_FIELDS %in% names(bundle$built)
need(all(receipt_present) || !any(receipt_present),
     "Candidate carries a partial unit-contract receipt: %s.",
     show_set(WATER_UNIT_RECEIPT_FIELDS[receipt_present]))
has_unit_contract <- all(receipt_present)

candidate_bundle_sha256 <- digest::digest(
  file = "data/neon_swc.rds", algo = "sha256"
)
baseline_bundle_sha256 <- digest::digest(
  file = baseline_path, algo = "sha256"
)

if (!has_unit_contract) {
  need(identical(candidate_bundle_sha256, WATER_LEGACY_BUNDLE_SHA256),
       paste0(
         "Receipt-free candidate is not the exact known legacy bundle ",
         "(candidate SHA-256 %s)."
       ), candidate_bundle_sha256)
  need(water_legacy_unit_contract_ok(candidate_bundle_sha256,
                                     baseline_bundle_sha256),
       paste0(
         "Receipt-free candidate differs from the trusted base/main bundle ",
         "(candidate %s; base %s)."
       ), candidate_bundle_sha256, baseline_bundle_sha256)
} else {
  need(scalar_character(bundle$built$unit_policy) &&
         bundle$built$unit_policy %in% WATER_UNIT_ACCEPTED_PRODUCER_POLICIES,
       "Candidate carries an unexpected unit policy: %s.",
       show_set(bundle$built$unit_policy))
  # v5 producer bundles carry the identity-keyed value-quarantine receipt; a
  # v4 producer bundle must not (its runtime view applies the quarantine).
  quarantine_problems <- water_value_quarantine_receipt_problems(bundle$built)
  need(!length(quarantine_problems),
       "Candidate value-quarantine receipt is invalid: %s.",
       show_set(quarantine_problems))
  need(scalar_integer(bundle$built$n_unit_values_changed) &&
         identical(bundle$built$n_unit_values_changed, 0L),
       "Candidate unit value-change count must be the exact integer 0L.")
  need(scalar_integer(bundle$built$n_unit_labels_rewritten) &&
         bundle$built$n_unit_labels_rewritten >= 0L,
       "Candidate unit-label rewrite count must be a non-negative integer scalar.")
  need(scalar_integer(bundle$built$n_unit_rows_excluded) &&
         bundle$built$n_unit_rows_excluded >= 0L,
       "Candidate unit-row exclusion count must be a non-negative integer scalar.")
  need(scalar_character(bundle$built$unit_rewrite_receipt_sha256) &&
         grepl("^[0-9a-f]{64}$",
               bundle$built$unit_rewrite_receipt_sha256),
       "Candidate unit-rewrite receipt SHA-256 is malformed.")
  need(scalar_character(bundle$built$unit_exclusion_receipt_sha256) &&
         grepl("^[0-9a-f]{64}$",
               bundle$built$unit_exclusion_receipt_sha256),
       "Candidate unit-exclusion receipt SHA-256 is malformed.")

  label_receipt <- bundle$built$unit_label_rewrites
  label_names <- c(
    "analyte", "from_unit", "to_unit", "required_laboratory",
    "n_rewritten", "n_target_source"
  )
  need(is.data.frame(label_receipt) &&
         identical(names(label_receipt), label_names),
       "Candidate unit-rewrite receipt schema changed.")
  label_receipt <- label_receipt[order(label_receipt$analyte),
                                 , drop = FALSE]
  rownames(label_receipt) <- NULL
  expected_labels <- WATER_UNIT_LABEL_REWRITES[
    order(WATER_UNIT_LABEL_REWRITES$analyte), , drop = FALSE
  ]
  rownames(expected_labels) <- NULL
  need(identical(label_receipt[1:4], expected_labels),
       "Candidate unit-rewrite pair allowlist differs from reviewed policy.")
  need(identical(label_receipt$required_laboratory,
                 rep("EcoCore_CSU", 12L)),
       "Candidate unit-rewrite laboratory provenance differs from policy.")
  need(is.integer(label_receipt$n_rewritten) &&
         is.integer(label_receipt$n_target_source) &&
         !anyNA(label_receipt$n_rewritten) &&
         !anyNA(label_receipt$n_target_source) &&
         all(label_receipt$n_rewritten >= 0L) &&
         all(label_receipt$n_target_source >= 0L),
       "Candidate unit-rewrite pair counts are not exact non-negative integers.")
  active <- label_receipt$n_rewritten > 0L
  need(!any(active & label_receipt$n_target_source == 0L),
       "Candidate unit-label rewrite lacks an established target label.")
  need(identical(
    bundle$built$n_unit_labels_rewritten,
    as.integer(sum(label_receipt$n_rewritten))
  ), "Candidate total unit-label rewrite count disagrees with pair receipt.")
  need(identical(
    bundle$built$unit_rewrite_receipt_sha256,
    water_unit_receipt_sha256(label_receipt)
  ), "Candidate unit-rewrite receipt SHA-256 does not match its pair counts.")

  exclusion_receipt <- bundle$built$unit_row_exclusions
  exclusion_names <- c(
    "site", "collectDate", "analyte", "from_unit", "reason",
    "max_source_rows", "n_excluded"
  )
  need(is.data.frame(exclusion_receipt) &&
         identical(names(exclusion_receipt), exclusion_names),
       "Candidate unit-row exclusion receipt schema changed.")
  exclusion_receipt <- exclusion_receipt[order(
    exclusion_receipt$analyte, exclusion_receipt$site,
    exclusion_receipt$collectDate
  ), , drop = FALSE]
  rownames(exclusion_receipt) <- NULL
  policy_identities <- water_unit_identities_for_policy(bundle$built$unit_policy)
  exclusion_rule_index <- match(
    water_unit_rule_key(policy_identities$analyte,
                        policy_identities$from_unit),
    water_unit_rule_key(WATER_UNIT_EXCLUSION_RULES$analyte,
                        WATER_UNIT_EXCLUSION_RULES$from_unit)
  )
  expected_exclusions <- data.frame(
    site = policy_identities$site,
    collectDate = policy_identities$collectDate,
    analyte = policy_identities$analyte,
    from_unit = policy_identities$from_unit,
    reason = WATER_UNIT_EXCLUSION_RULES$reason[exclusion_rule_index],
    max_source_rows = policy_identities$max_source_rows,
    stringsAsFactors = FALSE
  )
  expected_exclusions <- expected_exclusions[order(
    expected_exclusions$analyte, expected_exclusions$site,
    expected_exclusions$collectDate
  ), , drop = FALSE]
  rownames(expected_exclusions) <- NULL
  need(identical(exclusion_receipt[1:6], expected_exclusions),
       "Candidate audited unit-exclusion identities differ from policy.")
  need(is.integer(exclusion_receipt$n_excluded) &&
         !anyNA(exclusion_receipt$n_excluded) &&
         all(exclusion_receipt$n_excluded >= 0L) &&
         all(exclusion_receipt$n_excluded <=
               exclusion_receipt$max_source_rows),
       "Candidate unit exclusion counts violate audited identity bounds.")
  need(identical(
    bundle$built$n_unit_rows_excluded,
    as.integer(sum(exclusion_receipt$n_excluded))
  ), "Candidate total unit-row exclusion count disagrees with identity receipt.")
  need(identical(
    bundle$built$unit_exclusion_receipt_sha256,
    water_unit_receipt_sha256(exclusion_receipt)
  ), "Candidate unit-exclusion receipt SHA-256 does not match its identities.")

  units_by_analyte <- split(as.character(bundle$swc_long$units),
                            as.character(bundle$swc_long$analyte))
  noncanonical <- names(units_by_analyte)[!vapply(
    units_by_analyte,
    function(x) !anyNA(x) && all(nzchar(x)) && length(unique(x)) == 1L,
    logical(1)
  )]
  need(!length(noncanonical),
       "Candidate analytes lack one canonical non-missing unit: %s.",
       show_set(noncanonical))
  wrong_targets <- names(WATER_ESTABLISHED_UNIT_TARGETS)[vapply(
    names(WATER_ESTABLISHED_UNIT_TARGETS),
    function(a) !identical(unique(units_by_analyte[[a]]),
                           unname(WATER_ESTABLISHED_UNIT_TARGETS[[a]])),
    logical(1)
  )]
  need(!length(wrong_targets),
       "Candidate established analyte unit target changed: %s.",
       show_set(wrong_targets))
}

# The codebook is a release artifact, not an advisory file. Validate its version
# and provenance independently, then reconcile its analyte dictionary with the
# exact effective runtime view. For the known receipt-free legacy bundle this is
# intentionally stricter than raw analyte_meta: the shared runtime boundary
# removes the 48 audited mismatch groups before any app/index/export use.
runtime_rows <- split(
  seq_len(nrow(runtime_long)), as.character(runtime_long$analyte)
)
runtime_n <- vapply(runtime_rows[candidate_analytes], length, integer(1))
runtime_n_sites <- vapply(
  runtime_rows[candidate_analytes],
  function(i) length(unique(as.character(runtime_long$site[i]))), integer(1)
)
runtime_n_below <- vapply(
  runtime_rows[candidate_analytes],
  function(i) sum(runtime_long$belowDetection[i]), integer(1)
)
runtime_units <- vapply(
  runtime_rows[candidate_analytes],
  function(i) unique(as.character(runtime_long$units[i])), character(1)
)
codebook_lines <- readLines("data/codebook.csv", warn = FALSE)
v5_producer <- has_unit_contract &&
  identical(bundle$built$unit_policy, WATER_UNIT_POLICY)
# 1.2.0 = the export schema with partial_below and release (v4 and v5
# producer bundles); the receipt-free legacy bundle keeps 1.0.0.
expected_codebook_version <- if (has_unit_contract) "1.2.0" else "1.0.0"
pre_v5_na <- "not recorded: this bundle predates the v5 producer"
expected_codebook_header <- c(
  sprintf(
    paste0(
      "# NEON Surface Water Chemistry codebook | version %s | ",
      "product %s | built %s"
    ),
    expected_codebook_version, bundle$built$product,
    substr(bundle$built$when, 1L, 10L)
  ),
  paste0(
    "# section=tidy_long_export documents the in-app Tidy CSV columns ",
    "(the keep-vector); section=analyte_dictionary documents every emitted analyte"
  ),
  paste0(
    "# units 'NA' = not applicable for schema rows; emitted analyte rows ",
    "carry explicit reviewed targets"
  )
)
need(length(codebook_lines) >= 4L &&
       identical(codebook_lines[seq_along(expected_codebook_header)],
                 expected_codebook_header) &&
       identical(which(startsWith(codebook_lines, "#")), 1:3),
     "Codebook header, version, product, or build provenance changed.")
codebook <- tryCatch(
  utils::read.csv(
    "data/codebook.csv", comment.char = "#", check.names = FALSE,
    stringsAsFactors = FALSE, na.strings = character(0)
  ),
  error = function(e) fail("Cannot parse data/codebook.csv: %s",
                           conditionMessage(e))
)
codebook_columns <- c(
  "name", "type", "units", "allowed", "definition", "na_semantics",
  "section"
)
need(is.data.frame(codebook) && identical(names(codebook), codebook_columns) &&
       !anyNA(codebook) &&
       all(vapply(codebook, is.character, logical(1))),
     "Codebook table schema or scalar types changed.")
need(all(nzchar(codebook$name)) && !anyDuplicated(codebook$name) &&
       all(nzchar(codebook$allowed)) && all(nzchar(codebook$definition)) &&
       all(nzchar(codebook$na_semantics)),
     "Codebook contains duplicate, empty, or undocumented rows.")
need(identical(sort(unique(codebook$section)),
               c("analyte_dictionary", "tidy_long_export")),
     "Codebook section roster changed.")

long_export_keep <- c(
  "site", "collectDate", "analyte", "analyte_label", "value", "units",
  "n_reps", "value_sd", "below_detection", "partial_below",
  "implausible_extreme", "lab_flag", "source", "product", "release"
)
long_types <- c(
  site = "character", collectDate = "Date", analyte = "character",
  analyte_label = "character", value = "numeric", units = "character",
  n_reps = "integer", value_sd = "numeric", below_detection = "logical",
  partial_below = "logical",
  implausible_extreme = "logical", lab_flag = "character",
  source = "character", product = "character", release = "character"
)
long_units <- c(
  site = "NA", collectDate = "ISO date", analyte = "NA",
  analyte_label = "NA", value = "see units column (canonical per analyte)",
  units = "NA", n_reps = "count", value_sd = "same as value",
  below_detection = "NA", partial_below = "NA", implausible_extreme = "NA",
  lab_flag = "NA", source = "NA", product = "NA", release = "NA"
)
long_allowed <- c(
  site = "NEON 4-letter site code", collectDate = "YYYY-MM-DD",
  analyte = "raw analyte code", analyte_label = "free text",
  value = ">= 0 typical", units = "canonical NEON unit string",
  n_reps = ">= 1", value_sd = ">= 0",
  below_detection = "TRUE/FALSE", partial_below = "TRUE/FALSE",
  implausible_extreme = "TRUE/FALSE",
  release = "RELEASE-YYYY | PROVISIONAL",
  lab_flag = if (has_unit_contract) {
    "sorted distinct NEON externalLabDataQF codes joined by ' | '"
  } else {
    "NEON externalLabDataQF codes"
  },
  source = "External Lab | Field Probe", product = "DP1.20093.001"
)
long_definition <- c(
  site = "NEON aquatic site where the sample was collected",
  collectDate = "Field collection date (sub-day time dropped)",
  analyte = "NEON analyte identifier (join key to the analyte dictionary)",
  analyte_label = "Human-readable analyte name",
  value = if (v5_producer) {
    paste0(
      "Mean of the detected replicates for the site-date-analyte; the mean ",
      "of every replicate when all are below the detection limit"
    )
  } else {
    paste0(
      "Replicate-mean concentration / measurement for the ",
      "site-date-analyte"
    )
  },
  units = paste0(
    "Pinned established unit for the analyte; UV absorbance = ",
    "'absorbance units'"
  ),
  n_reps = "Number of lab/field replicates collapsed into value",
  value_sd = if (v5_producer) {
    "Standard deviation of the replicate values used for value"
  } else {
    "Standard deviation across replicates before collapse"
  },
  below_detection = paste0(
    if (v5_producer) "Every" else "Any",
    " replicate reported below the analytical detection limit ",
    "(value kept, never substituted)"
  ),
  partial_below = paste0(
    "Some but not all replicates reported below the detection limit; ",
    "value then uses the detected replicates only"
  ),
  release = "NEON release tag of the site-month the row came from",
  implausible_extreme = paste0(
    "Flagged above the plausibility ceiling; kept in this raw export, ",
    "excluded from fits/maps/STL/glm"
  ),
  lab_flag = if (has_unit_contract) {
    "All distinct external-lab quality flags across the collapsed replicates"
  } else {
    "External-lab quality flag (e.g. legacyData, formatChange)"
  },
  source = "Measurement origin",
  product = "NEON data product code"
)
long_na_semantics <- c(
  site = "never NA", collectDate = "never NA", analyte = "never NA",
  analyte_label = "never NA",
  value = if (v5_producer) {
    paste0(
      "NA when every replicate was a non-detect reported with a blank ",
      "concentration"
    )
  } else {
    "NA only if all replicates were non-numeric"
  },
  units = "never NA after canonicalization", n_reps = "never NA",
  value_sd = if (v5_producer) {
    "NA when fewer than 2 replicate values are used for value"
  } else {
    "NA when n_reps == 1"
  },
  below_detection = "never NA",
  partial_below = if (v5_producer) "never NA" else pre_v5_na,
  release = if (v5_producer) {
    "NA when the build did not record a release for the site-month"
  } else {
    pre_v5_na
  },
  implausible_extreme = "never NA", lab_flag = if (has_unit_contract) {
    "NA when every replicate is unflagged"
  } else {
    "NA when unflagged"
  },
  source = "never NA", product = "never NA"
)
long_codebook <- codebook[codebook$section == "tidy_long_export", , drop = FALSE]
need(identical(long_codebook$name, long_export_keep),
     "Codebook tidy-export column roster or order changed.")
need(identical(long_codebook$type, unname(long_types[long_export_keep])) &&
       identical(long_codebook$units, unname(long_units[long_export_keep])),
     "Codebook tidy-export types or units changed.")
need(identical(long_codebook$allowed,
               unname(long_allowed[long_export_keep])) &&
       identical(long_codebook$definition,
                 unname(long_definition[long_export_keep])) &&
       identical(long_codebook$na_semantics,
                 unname(long_na_semantics[long_export_keep])),
     paste0(
       "Codebook tidy-export allowed values, definitions, or NA semantics ",
       "differ from the reviewed contract."
     ))

analyte_codebook <- codebook[
  codebook$section == "analyte_dictionary", , drop = FALSE
]
need(nrow(analyte_codebook) == length(candidate_analytes) &&
       identical(sort(analyte_codebook$name), candidate_analytes) &&
       all(analyte_codebook$type == "numeric") &&
       all(analyte_codebook$allowed == ">= 0 typical"),
     "Codebook analyte roster or scalar contract changed.")
analyte_codebook <- analyte_codebook[
  match(candidate_analytes, analyte_codebook$name), , drop = FALSE
]
expected_codebook_units <- ifelse(
  is.na(runtime_units) | !nzchar(runtime_units), "NA", runtime_units
)
expected_codebook_definition <- sprintf(
  "Analyte '%s': %d obs across %d sites; canonical unit shown",
  candidate_analytes, runtime_n, runtime_n_sites
)
meta_pct_below <- ifelse(
  is.finite(runtime_n) & runtime_n > 0L,
  round(runtime_n_below / runtime_n, 4L), NA_real_
)
expected_codebook_na <- sprintf(
  "%s below detection (kept, not substituted)",
  ifelse(
    is.na(meta_pct_below), "0%", paste0(round(100 * meta_pct_below), "%")
  )
)
need(identical(analyte_codebook$units,
               unname(expected_codebook_units)),
     "Codebook analyte units disagree with the candidate bundle.")
need(identical(analyte_codebook$definition,
               unname(expected_codebook_definition)) &&
       identical(analyte_codebook$na_semantics,
                 unname(expected_codebook_na)),
     "Codebook analyte counts disagree with the candidate bundle.")

if (!requireNamespace("jsonlite", quietly = TRUE))
  fail("jsonlite is required to verify manifest.json.")
manifest <- jsonlite::fromJSON("manifest.json", simplifyVector = FALSE)
manifest_files <- names(manifest$files)
expected_manifest_files <- sort(setdiff(required_paths, "manifest.json"))
missing_manifest_files <- setdiff(expected_manifest_files, manifest_files)
unexpected_manifest_files <- setdiff(manifest_files, expected_manifest_files)
need(!length(missing_manifest_files) && !length(unexpected_manifest_files),
     paste0(
       "Manifest runtime file allowlist changed (missing: %s; ",
       "unexpected: %s)."
     ),
     show_set(missing_manifest_files), show_set(unexpected_manifest_files))
for (path in manifest_files) {
  actual <- unname(tools::md5sum(path))
  declared <- manifest$files[[path]]$checksum
  need(identical(actual, declared),
       "Manifest checksum mismatch for %s.", path)
}
packages <- names(manifest$packages)
need(!any(tolower(packages) %in% c("neonutilities", "arrow")),
     "Data-pull packages leaked into the runtime manifest.")
direct_runtime_packages <- c(
  "shiny", "bslib", "bsicons", "dplyr", "tidyr", "readr", "lubridate",
  "plotly", "DT", "ggplot2", "shinycssloaders", "leaflet", "shinyjs",
  "cachem", "digest", "htmltools", "jsonlite", "tibble"
)
missing_runtime_packages <- setdiff(direct_runtime_packages, packages)
need(!length(missing_runtime_packages),
     "Manifest is missing direct runtime package(s): %s.",
     show_set(missing_runtime_packages))
need("users" %in% names(manifest), "Manifest lacks canonical users metadata.")
manifest_text <- paste(readLines("manifest.json", warn = FALSE), collapse = "\n")
need(!grepl("cloud[.]r-project[.]org|cran[.]rstudio[.]com|cran/(?:__linux__/jammy/)?latest",
            manifest_text, perl = TRUE),
     "Manifest contains a moving package repository.")
need(grepl("packagemanager[.]posit[.]co/cran/__linux__/jammy/2026-07-15",
           manifest_text),
     "Manifest does not carry the pinned 2026-07-15 package snapshot.")

lock_path <- file.path("config", "connect-manifest-packages-v1.json")
need(file.exists(lock_path), "Reviewed Connect package-lock fixture is missing.")
connect_lock <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)
snapshot <- "https://packagemanager.posit.co/cran/__linux__/jammy/2026-07-15"
need(identical(connect_lock$schema_version, 1L) &&
       identical(connect_lock$platform, "4.5.2") &&
       identical(connect_lock$locale, "C") &&
       identical(connect_lock$repository, snapshot) &&
       is.character(connect_lock$source_commit) &&
       grepl("^[0-9a-f]{40}$", connect_lock$source_commit),
     "Reviewed Connect package-lock metadata is invalid.")
need(identical(manifest$platform, connect_lock$platform) &&
       identical(manifest$locale, connect_lock$locale),
     "Manifest R platform/locale differs from the reviewed Connect lock.")
need(length(packages) == 103L &&
       identical(sort(packages), sort(names(connect_lock$packages))),
     "Manifest package-name closure differs from the reviewed Connect lock.")
manifest_sources <- vapply(
  manifest$packages, function(record) record$Source, character(1)
)
manifest_repositories <- vapply(
  manifest$packages, function(record) record$Repository, character(1)
)
manifest_remote_types <- vapply(
  manifest$packages,
  function(record) {
    value <- record$description$RemoteType
    if (is.null(value)) "" else value
  },
  character(1)
)
manifest_remote_repositories <- vapply(
  manifest$packages, function(record) record$description$RemoteRepos,
  character(1)
)
need(all(manifest_sources == "CRAN") &&
       all(manifest_repositories == snapshot) &&
       all(manifest_remote_repositories == snapshot) &&
       !any(manifest_remote_types == "url"),
     "Manifest package lock must use only the fixed standard CRAN snapshot.")
need(identical(manifest$packages, connect_lock$packages),
     "Manifest package records differ from the reviewed Connect lock.")

cat(sprintf(
  paste0(
    "Verified water-chemistry candidate: %d observations, %d analytes, ",
    "%d sites, through %s; unit policy %s ",
    paste0(
      "(%s missing-label rewrites, %s excluded source rows, ",
      "0 value changes; bundle SHA-256 %s).\n"
    )
  ),
  nrow(bundle$swc_long), length(unique(bundle$swc_long$analyte)),
  length(site_roster), bundle$built$data_through,
  if (has_unit_contract) bundle$built$unit_policy else "legacy-not-required",
  if (has_unit_contract) bundle$built$n_unit_labels_rewritten else "n/a",
  if (has_unit_contract) bundle$built$n_unit_rows_excluded else "n/a",
  candidate_bundle_sha256
))
