#----------------------------------------------------------------------
# build_swc_bundle.R  —  THE single source of truth for data/neon_swc.rds
# Both entry points (scripts/precompute_neon_data.R = download+cache, and
# scripts/build_rds_from_cache.R = build-from-cache) source this file and call
# build_swc_bundle(). One transform, one contract — they cannot drift.
#----------------------------------------------------------------------
suppressWarnings(suppressMessages({ library(dplyr); library(tidyr) }))
source(file.path("scripts", "water_unit_contract.R"))

PRODUCT_CODE <- "DP1.20093.001"
PRODUCT_URL  <- "https://data.neonscience.org/data-products/DP1.20093.001"

SITE_LABELS <- c(
  SYCA="Sycamore Creek, AZ", ARIK="Arikaree River, CO", BARC="Barco Lake, FL",
  BIGC="Upper Big Creek, CA", BLDE="Blacktail Deer Creek, WY", BLUE="Blue River, OK",
  BLWA="Black Warrior River, AL", CARI="Caribou Creek, AK", COMO="Como Creek, CO",
  CRAM="Crampton Lake, WI", CUPE="Rio Cupeyes, PR", FLNT="Flint River, GA",
  GUIL="Rio Guilarte, PR", HOPB="Hop Brook, MA", KING="Kings Creek, KS",
  LECO="LeConte Creek, TN", LEWI="Lewis Run, VA", LIRO="Little Rock Lake, WI",
  MART="Martha Creek, WA", MAYF="Mayfield Creek, AL", MCDI="McDiffett Creek, KS",
  MCRA="McRae Creek, OR", OKSR="Oksrukuyik Creek, AK", POSE="Posey Creek, VA",
  PRIN="Pringle Creek, TX", PRLA="Prairie Lake, ND", PRPO="Prairie Pothole, ND",
  REDB="Red Butte Creek, UT", SUGG="Suggs Lake, FL", TECR="Teakettle Creek, CA",
  TOMB="Lower Tombigbee River, AL", TOOK="Toolik Lake, AK",
  WALK="Walker Branch, TN", WLOU="West St Louis Creek, CO")

# NEON ships below-detection as the strings "ND"/"BDL" (sometimes "1") — NOT 0/1.
.below_codes <- c("1", "ND", "BDL", "BD", "TRUE", "true")

# API/cache enumeration order is not scientific information. Canonically order
# the effective rows after unit-policy filtering so floating-point mean/sd
# reductions and every derived byte reproduce from the signed, sorted replay.
canonical_water_raw_order <- function(x) {
  order_columns <- c(
    "site", "collectDate", "analyte", "value", "units", "below",
    "labFlag", "laboratoryName", "source"
  )
  stopifnot(is.data.frame(x), all(order_columns %in% names(x)))
  order_keys <- lapply(x[order_columns], function(value) {
    if (is.character(value)) enc2utf8(value) else value
  })
  row_order <- do.call(order, c(
    order_keys, list(na.last = TRUE, method = "radix")
  ))
  x[row_order, , drop = FALSE]
}

# Replicate groups can legitimately carry more than one external-lab quality
# flag. Preserve every distinct nonempty code in a deterministic representation
# instead of selecting whichever flagged row happened to arrive first.
collapse_water_lab_flags <- function(x) {
  flags <- enc2utf8(as.character(x))
  flags <- sort(unique(flags[!is.na(flags) & nzchar(flags)]), method = "radix")
  if (!length(flags)) NA_character_ else paste(flags, collapse = " | ")
}

# NEON release tag text: trimmed, with "" read as not recorded (NA).
clean_water_release <- function(x) {
  x <- trimws(enc2utf8(as.character(x)))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

# One release tag per collapsed group. Replicates of one site-date-analyte come
# from one site-month, so two distinct tags mean the inputs were mixed up.
collapse_water_release <- function(x) {
  tags <- unique(x[!is.na(x)])
  if (length(tags) > 1L) {
    stop(sprintf(
      "Replicates of one site-date-analyte carry more than one NEON release: %s",
      paste(sort(tags, method = "radix"), collapse = ", ")
    ), call. = FALSE)
  }
  if (length(tags)) tags else NA_character_
}

# The replicate values a collapsed row reports (audit P2, 2026-10): when any
# replicate is detected, only the detected values; when every replicate is below
# detection, every numeric value; numeric(0) when none is numeric (a group of
# blank-concentration non-detects).
water_replicate_values <- function(value, below) {
  detected <- !below & !is.na(value)
  if (any(detected)) value[detected] else value[!is.na(value)]
}

# Visits NEON could not sample (effort audit 2026-12, D3). NEON records them in
# swc_fieldSuperParent$samplingImpractical; "OK" means sampled. Those rows carry
# no values, so the field pivot below drops them. This keeps one row per site,
# date and code (the code verbatim, trimmed) with the number of parent rows.
# NULL when the input has no samplingImpractical value at all (a cache build, or
# a bundle from before the column was captured); a zero-row frame when every
# recorded visit was "OK". The app does not read it: decode the codes by exact
# token from NEON's variables file before using them.
water_sampling_impractical <- function(field_raw) {
  if (is.null(field_raw) || !"samplingImpractical" %in% names(field_raw)) return(NULL)
  code <- trimws(enc2utf8(as.character(field_raw$samplingImpractical)))
  code[!is.na(code) & !nzchar(code)] <- NA_character_
  if (all(is.na(code))) return(NULL)
  hit <- !is.na(code) & tolower(code) != "ok"
  d <- tibble(site = as.character(field_raw$site[hit]),
              collectDate = as.Date(substr(as.character(field_raw$collectDate[hit]), 1, 10)),
              samplingImpractical = code[hit]) %>%
    filter(!is.na(site), !is.na(collectDate)) %>%
    count(site, collectDate, samplingImpractical, name = "n") %>%
    arrange(site, collectDate, samplingImpractical)
  out <- as.data.frame(d, stringsAsFactors = FALSE)
  out$n <- as.integer(out$n)
  rownames(out) <- NULL
  out
}

# Release summary written to built$neon_releases: one row per recorded tag.
water_release_summary <- function(release, collectDate) {
  keep <- !is.na(release)
  tags <- sort(unique(release[keep]), method = "radix")
  if (!length(tags)) {
    return(data.frame(release = character(), n = integer(),
                      first = character(), last = character(),
                      stringsAsFactors = FALSE))
  }
  rows <- lapply(tags, function(tag) {
    d <- collectDate[keep & release == tag]
    data.frame(release = tag, n = as.integer(length(d)),
               first = format(min(d), "%Y-%m-%d"),
               last = format(max(d), "%Y-%m-%d"),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# lab_raw  : stacked external-lab rows; cols = site, collectDate, analyte,
#            analyteConcentration, analyteUnits, belowDetectionQF, externalLabDataQF
# field_raw: stacked field-probe rows; cols = site, collectDate, waterTemp,
#            dissolvedOxygen, specificConductance (+ optional release)
# coords   : per-site tibble; cols = site, neonName, domain, state, lat, long, siteType
# partial  : TRUE if built from an incomplete pull
build_swc_bundle <- function(lab_raw, field_raw, coords, partial = FALSE) {

  if (!"laboratoryName" %in% names(lab_raw)) {
    lab_raw$laboratoryName <- NA_character_
  }
  # Sampling location per source row (NEON namedLocation). Before 2018 a lake's
  # inlet and outlet samples share a date with the buoy sample and collapse into
  # one row; the set of locations behind each row is kept (effort audit D3).
  if (!"namedLocation" %in% names(lab_raw)) {
    lab_raw$namedLocation <- rep(NA_character_, nrow(lab_raw))
  }
  # NEON release tag per source row (precompute_neon_data.R); absent for cache
  # builds, in which case the value-quarantine release check is skipped.
  has_release <- "release" %in% names(lab_raw)
  if (!has_release) lab_raw$release <- rep(NA_character_, nrow(lab_raw))

  lab_long <- lab_raw %>%
    transmute(site, collectDate = as.Date(substr(collectDate, 1, 10)),
              analyte, value = suppressWarnings(as.numeric(analyteConcentration)),
              units = analyteUnits,
              below = as.character(belowDetectionQF) %in% .below_codes,
              labFlag = as.character(externalLabDataQF),
              laboratoryName = as.character(laboratoryName),
              namedLocation = as.character(namedLocation),
              release = clean_water_release(release),
              source = "External Lab") %>%
    # Since spring 2022 NEON reports a non-detect with a blank concentration
    # and "ND" in belowDetectionQF (change log 2022-08-18). Keep those rows so
    # censoring rates stay honest; drop only blank values that are not NDs.
    filter(!is.na(collectDate), !is.na(value) | below)

  impractical <- water_sampling_impractical(field_raw)
  field_long <- if (!is.null(field_raw) && nrow(field_raw)) {
    if (!"release" %in% names(field_raw)) {
      field_raw$release <- rep(NA_character_, nrow(field_raw))
    }
    if (!"namedLocation" %in% names(field_raw)) {
      field_raw$namedLocation <- rep(NA_character_, nrow(field_raw))
    }
    field_raw %>%
      mutate(collectDate = as.Date(substr(collectDate, 1, 10)),
             release = clean_water_release(release)) %>%
      pivot_longer(any_of(c("waterTemp","dissolvedOxygen","specificConductance")),
                   names_to = "a0", values_to = "v") %>%
      filter(!is.na(v), !is.na(collectDate)) %>%
      transmute(site, collectDate,
                analyte = recode(a0, waterTemp = "waterTemp",
                                 dissolvedOxygen = "dissolvedOxygenField",
                                 specificConductance = "specificConductanceField"),
                value = suppressWarnings(as.numeric(v)),
                units = recode(a0, waterTemp = "celsius",
                               dissolvedOxygen = "milligramsPerLiter",
                               specificConductance = "microsiemensPerCentimeter"),
                below = FALSE, labFlag = NA_character_,
                namedLocation = as.character(namedLocation), release,
                source = "Field Probe")
  } else tibble()

  raw_long <- bind_rows(lab_long, field_long)

  # ---- FAIR units (review finding #4): explicit label-repair contract --------
  # Missing metadata labels may be filled only under the exact established
  # target map. Non-missing mismatches are never relabelled: only audited legacy
  # identities may be quarantined. In particular, residual TPC/TPN `milligram`
  # labels conflict with NEON's current conversion notice; they remain unresolved
  # legacy anomalies and are excluded with a receipt rather than guessed at.
  values_before_unit_labels <- raw_long$value
  unit_result <- canonicalize_water_unit_labels(
    raw_long$site, raw_long$collectDate, as.character(raw_long$analyte),
    raw_long$value, raw_long$units, raw_long$laboratoryName
  )
  raw_long <- raw_long[unit_result$keep, , drop = FALSE]
  raw_long$units <- unit_result$units
  stopifnot(identical(raw_long$value,
                      values_before_unit_labels[unit_result$keep]))

  # ---- Identity-keyed value quarantine (v5) -----------------------------------
  # USGS_NWQA Fe/Mn at six sites, 2012-01-31..2016-06-19: microgram values
  # labelled mg/L (NEON change log 2026-04-21). Removed BEFORE the replicate
  # collapse, with a receipt; never rescaled.
  values_before_quarantine <- raw_long$value
  quarantine_result <- apply_water_value_quarantine(
    raw_long$site, raw_long$collectDate, as.character(raw_long$analyte),
    raw_long$value, raw_long$units, raw_long$laboratoryName,
    release = if (has_release) raw_long$release else NULL
  )
  raw_long <- raw_long[quarantine_result$keep, , drop = FALSE]
  stopifnot(identical(raw_long$value,
                      values_before_quarantine[quarantine_result$keep]))
  raw_long <- canonical_water_raw_order(raw_long)

  # Collapse replicates -> one row per site/date/analyte, KEEPING the replicate
  # count + spread. belowDetection = every replicate below the detection limit;
  # partialBelow = some but not all. value and value_sd use the detected
  # replicates when any is detected (water_replicate_values). Units are canonical
  # per analyte, every distinct lab flag, laboratory name and sampling location
  # is retained (" | "-joined, sorted; NA when none was recorded), and the one
  # NEON release tag of the group is carried.
  swc_long <- raw_long %>%
    group_by(site, collectDate, analyte) %>%
    summarise(value_sd = {                                  # spread BEFORE collapse
                used <- water_replicate_values(value, below)
                if (length(used) > 1L) stats::sd(used) else NA_real_
              },
              n_reps = dplyr::n(),
              n_below_reps = sum(below),
              belowDetection = as.integer(n_below_reps == n_reps),
              partialBelow = as.integer(n_below_reps > 0L &
                                          n_below_reps < n_reps),
              units = dplyr::first(units),
              source = dplyr::first(source),
              labFlag = collapse_water_lab_flags(labFlag),
              laboratoryName = collapse_water_lab_flags(laboratoryName),
              namedLocation = collapse_water_lab_flags(namedLocation),
              release = collapse_water_release(release),
              value = {                                     # collapse LAST
                used <- water_replicate_values(value, below)
                if (length(used)) mean(used) else NA_real_
              },
              .groups = "drop") %>%
    select(-n_below_reps) %>%
    relocate(value, .after = analyte) %>%
    arrange(site, analyte, collectDate)
  swc_long$release <- as.character(swc_long$release)

  # Fail loud if the grain is wrong (a silent pivot-mean would hide it)
  stopifnot(!anyDuplicated(swc_long[c("site", "collectDate", "analyte")]))

  swc_wide <- swc_long %>% select(site, collectDate, analyte, value) %>%
    pivot_wider(names_from = analyte, values_from = value)

  analyte_meta <- swc_long %>% group_by(analyte) %>%
    summarise(units = dplyr::first(units), n = dplyr::n(), n_sites = dplyr::n_distinct(site),
              n_below = sum(belowDetection), source = dplyr::first(source), .groups = "drop") %>%
    arrange(desc(n))

  site_cov <- swc_long %>% group_by(site) %>%
    summarise(n_obs = dplyr::n(), n_analytes = dplyr::n_distinct(analyte),
              first = min(collectDate), last = max(collectDate),
              n_dates = dplyr::n_distinct(collectDate), .groups = "drop")

  present <- sort(unique(swc_long$site))
  sites_meta <- tibble(site = present, siteName = unname(SITE_LABELS[present])) %>%
    left_join(coords, by = "site") %>% left_join(site_cov, by = "site")
  # stable schema even if a coord fetch failed
  for (cc in c("neonName","domain","state","siteType")) if (!cc %in% names(sites_meta)) sites_meta[[cc]] <- NA_character_
  for (cc in c("lat","long")) if (!cc %in% names(sites_meta)) sites_meta[[cc]] <- NA_real_

  built <- list(
    when = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    product = PRODUCT_CODE, partial = isTRUE(partial),
    n_obs = nrow(swc_long), n_sites = dplyr::n_distinct(swc_long$site),
    n_analytes = dplyr::n_distinct(swc_long$analyte),
    data_through = as.character(max(swc_long$collectDate)),
    n_below = sum(swc_long$belowDetection),
    unit_policy = WATER_UNIT_POLICY,
    n_unit_labels_rewritten = as.integer(sum(
      unit_result$label_receipt$n_rewritten
    )),
    n_unit_rows_excluded = as.integer(sum(
      unit_result$exclusion_receipt$n_excluded
    )),
    n_unit_values_changed = 0L,
    unit_label_rewrites = unit_result$label_receipt,
    unit_rewrite_receipt_sha256 = unit_result$label_receipt_sha256,
    unit_row_exclusions = unit_result$exclusion_receipt,
    unit_exclusion_receipt_sha256 = unit_result$exclusion_receipt_sha256,
    n_value_rows_quarantined = quarantine_result$n_rows_quarantined,
    value_quarantine_receipt = quarantine_result$receipt,
    value_quarantine_receipt_sha256 = quarantine_result$receipt_sha256)
  if (!is.null(impractical)) built$sampling_impractical <- impractical
  if (has_release) {
    built$neon_releases <- water_release_summary(swc_long$release,
                                                 swc_long$collectDate)
    provisional <- swc_long$collectDate[swc_long$release %in% "PROVISIONAL"]
    built$provisional_from <- if (length(provisional)) {
      format(min(provisional), "%Y-%m-%d")
    } else {
      NA_character_
    }
  }

  bundle <- list(swc_long = swc_long, swc_wide = swc_wide, sites_meta = sites_meta,
                 analyte_meta = analyte_meta, built = built)
  validate_bundle(bundle)
  bundle
}

# Contract assertion — stops the build if the schema the app depends on drifts.
validate_bundle <- function(b) {
  need_long <- c("site","collectDate","analyte","value","value_sd","n_reps",
                 "units","source","belowDetection","labFlag")
  units_by_analyte <- split(as.character(b$swc_long$units),
                            as.character(b$swc_long$analyte))
  canonical_units <- vapply(
    units_by_analyte,
    function(x) !anyNA(x) && all(nzchar(x)) && length(unique(x)) == 1L,
    logical(1)
  )
  stopifnot(all(need_long %in% names(b$swc_long)),
            inherits(b$swc_long$collectDate, "Date"),
            length(canonical_units) > 0L,
            all(canonical_units),
            all(c("site","siteName","domain","state","lat","long",
                  "n_obs","n_analytes","first","last") %in% names(b$sites_meta)),
            all(c("when","product","partial","n_obs","n_sites","n_analytes",
                  WATER_UNIT_RECEIPT_FIELDS) %in% names(b$built)),
            isTRUE(b$built$unit_policy %in%
                     WATER_UNIT_ACCEPTED_PRODUCER_POLICIES),
            length(b$built$unit_policy) == 1L,
            !length(water_value_quarantine_receipt_problems(b$built)),
            is.integer(b$built$n_unit_labels_rewritten),
            length(b$built$n_unit_labels_rewritten) == 1L,
            !is.na(b$built$n_unit_labels_rewritten),
            b$built$n_unit_labels_rewritten >= 0L,
            is.integer(b$built$n_unit_rows_excluded),
            length(b$built$n_unit_rows_excluded) == 1L,
            !is.na(b$built$n_unit_rows_excluded),
            b$built$n_unit_rows_excluded >= 0L,
            identical(b$built$n_unit_values_changed, 0L),
            is.data.frame(b$built$unit_label_rewrites),
            is.data.frame(b$built$unit_row_exclusions),
            identical(
              b$built$unit_rewrite_receipt_sha256,
              water_unit_receipt_sha256(b$built$unit_label_rewrites)
            ),
            identical(
              b$built$unit_exclusion_receipt_sha256,
              water_unit_receipt_sha256(b$built$unit_row_exclusions)
            ),
            identical(
              b$built$n_unit_labels_rewritten,
              as.integer(sum(b$built$unit_label_rewrites$n_rewritten))
            ),
            identical(
              b$built$n_unit_rows_excluded,
              as.integer(sum(b$built$unit_row_exclusions$n_excluded))
            ))
  # v5 producer columns (2026-10): partialBelow and release on every row.
  if (identical(b$built$unit_policy, WATER_UNIT_POLICY)) {
    stopifnot(all(c("partialBelow", "release") %in% names(b$swc_long)),
              is.integer(b$swc_long$belowDetection),
              all(b$swc_long$belowDetection %in% c(0L, 1L)),
              is.integer(b$swc_long$partialBelow),
              all(b$swc_long$partialBelow %in% c(0L, 1L)),
              !any(b$swc_long$belowDetection == 1L &
                     b$swc_long$partialBelow == 1L),
              !any(b$swc_long$partialBelow == 1L & b$swc_long$n_reps < 2L),
              is.character(b$swc_long$release))
  }
  has_releases <- "neon_releases" %in% names(b$built)
  stopifnot(identical(has_releases, "provisional_from" %in% names(b$built)))
  if (has_releases) {
    rel <- b$built$neon_releases
    pf <- b$built$provisional_from
    stopifnot(is.data.frame(rel),
              identical(names(rel), c("release", "n", "first", "last")),
              is.character(rel$release), !anyNA(rel$release),
              !anyDuplicated(rel$release),
              is.integer(rel$n), !anyNA(rel$n), all(rel$n > 0L),
              is.character(rel$first), is.character(rel$last),
              all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", c(rel$first, rel$last))),
              all(rel$first <= rel$last),
              "release" %in% names(b$swc_long),
              identical(sum(rel$n), sum(!is.na(b$swc_long$release))),
              is.character(pf), length(pf) == 1L,
              is.na(pf) || grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", pf),
              identical(is.na(pf), !"PROVISIONAL" %in% rel$release))
  }
  invisible(TRUE)
}

# ---- Versioned column-level codebook (review finding #5) --------------------
# Emits codebook.csv next to neon_swc.rds. The dictionary is built by iterating
# the ACTUAL columns the app's tidy long export emits (the keep-vector) so it can
# never drift from what ships; every column carries type + units-or-NA + allowed +
# definition + NA-semantics. CODEBOOK_VERSION is stamped into the header.
# 1.2.0 = the export schema with partial_below and release, written for v4 and
# v5 producer bundles (v4 rows describe both columns as not recorded). The
# receipt-free legacy bundle keeps 1.0.0 but lists the same rows.
CODEBOOK_VERSION <- "1.2.0"          # v4 and v5 producer bundles
LEGACY_CODEBOOK_VERSION <- "1.0.0"   # receipt-free legacy bundle
# The keep-vector = the exact columns output$dl_long / long_slice() transmutes.
# Keep this list in lock-step with app.R long_slice().
LONG_EXPORT_KEEP <- c("site","collectDate","analyte","analyte_label","value","units",
                      "n_reps","value_sd","below_detection","partial_below",
                      "implausible_extreme","lab_flag","source","product",
                      "release")
# NA text for the v5 columns in a bundle written by an earlier producer.
CODEBOOK_PRE_V5_NA <- "not recorded: this bundle predates the v5 producer"
.CODEBOOK_DEFS <- list(
  site = list(type="character", units=NA, allowed="NEON 4-letter site code",
              def="NEON aquatic site where the sample was collected",
              na="never NA"),
  collectDate = list(type="Date", units="ISO date", allowed="YYYY-MM-DD",
              def="Field collection date (sub-day time dropped)", na="never NA"),
  analyte = list(type="character", units=NA, allowed="raw analyte code",
              def="NEON analyte identifier (join key to the analyte dictionary)", na="never NA"),
  analyte_label = list(type="character", units=NA, allowed="free text",
              def="Human-readable analyte name", na="never NA"),
  value = list(type="numeric", units="see units column (canonical per analyte)", allowed=">= 0 typical",
              def="Mean of the detected replicates for the site-date-analyte; the mean of every replicate when all are below the detection limit",
              na="NA when every replicate was a non-detect reported with a blank concentration"),
  units = list(type="character", units=NA, allowed="canonical NEON unit string",
              def="Pinned established unit for the analyte; UV absorbance = 'absorbance units'",
              na="never NA after canonicalization"),
  n_reps = list(type="integer", units="count", allowed=">= 1",
              def="Number of lab/field replicates collapsed into value", na="never NA"),
  value_sd = list(type="numeric", units="same as value", allowed=">= 0",
              def="Standard deviation of the replicate values used for value",
              na="NA when fewer than 2 replicate values are used for value"),
  below_detection = list(type="logical", units=NA, allowed="TRUE/FALSE",
              def="Every replicate reported below the analytical detection limit (value kept, never substituted)",
              na="never NA"),
  partial_below = list(type="logical", units=NA, allowed="TRUE/FALSE",
              def="Some but not all replicates reported below the detection limit; value then uses the detected replicates only",
              na="never NA"),
  implausible_extreme = list(type="logical", units=NA, allowed="TRUE/FALSE",
              def="Flagged above the plausibility ceiling; kept in this raw export, excluded from fits/maps/STL/glm",
              na="never NA"),
  lab_flag = list(type="character", units=NA,
              allowed="sorted distinct NEON externalLabDataQF codes joined by ' | '",
              def="All distinct external-lab quality flags across the collapsed replicates",
              na="NA when every replicate is unflagged"),
  source = list(type="character", units=NA, allowed="External Lab | Field Probe",
              def="Measurement origin", na="never NA"),
  product = list(type="character", units=NA, allowed="DP1.20093.001",
              def="NEON data product code", na="never NA"),
  release = list(type="character", units=NA, allowed="RELEASE-YYYY | PROVISIONAL",
              def="NEON release tag of the site-month the row came from",
              na="NA when the build did not record a release for the site-month")
)
# Definitions as written by producers before v5 (any-replicate flag, mean of
# every numeric replicate).
.CODEBOOK_PRE_V5_DEFS <- list(
  value = list(def="Replicate-mean concentration / measurement for the site-date-analyte",
               na="NA only if all replicates were non-numeric"),
  value_sd = list(def="Standard deviation across replicates before collapse",
                  na="NA when n_reps == 1"),
  below_detection = list(def="Any replicate reported below the analytical detection limit (value kept, never substituted)",
                         na="never NA"),
  partial_below = list(def=.CODEBOOK_DEFS$partial_below$def,
                       na=CODEBOOK_PRE_V5_NA),
  release = list(def=.CODEBOOK_DEFS$release$def, na=CODEBOOK_PRE_V5_NA)
)
write_codebook <- function(bundle, out = file.path("data","codebook.csv")) {
  receipt_present <- WATER_UNIT_RECEIPT_FIELDS %in% names(bundle$built)
  if (any(receipt_present) && !all(receipt_present)) {
    stop("Cannot write a codebook for a partial unit-contract receipt.",
         call. = FALSE)
  }
  current_producer <- all(receipt_present)
  if (current_producer &&
      !isTRUE(bundle$built$unit_policy %in%
                WATER_UNIT_ACCEPTED_PRODUCER_POLICIES)) {
    stop("Cannot write a current codebook for an unexpected unit policy.",
         call. = FALSE)
  }
  v5_producer <- current_producer &&
    identical(bundle$built$unit_policy, WATER_UNIT_POLICY)
  codebook_version <- if (current_producer) {
    CODEBOOK_VERSION
  } else {
    LEGACY_CODEBOOK_VERSION
  }
  keep <- LONG_EXPORT_KEEP
  rows <- lapply(keep, function(col) {
    d <- .CODEBOOK_DEFS[[col]]
    if (identical(col, "lab_flag") && !current_producer) {
      d <- list(
        type = "character", units = NA,
        allowed = "NEON externalLabDataQF codes",
        def = "External-lab quality flag (e.g. legacyData, formatChange)",
        na = "NA when unflagged"
      )
    }
    if (!v5_producer && col %in% names(.CODEBOOK_PRE_V5_DEFS)) {
      # Bundles before v5 dropped blank-concentration non-detects, flagged a
      # row when any replicate was below detection, and lack the v5 columns.
      d$def <- .CODEBOOK_PRE_V5_DEFS[[col]]$def
      d$na <- .CODEBOOK_PRE_V5_DEFS[[col]]$na
    }
    if (is.null(d)) d <- list(type="", units=NA, allowed="", def="(undocumented)", na="")
    tibble::tibble(name = col, type = d$type,
                   units = ifelse(is.na(d$units), "NA", d$units),
                   allowed = d$allowed, definition = d$def, na_semantics = d$na)
  })
  long_cb <- dplyr::bind_rows(rows)
  long_cb$section <- "tidy_long_export"

  # analyte dictionary section: one row per analyte actually emitted, with its
  # canonical unit + coverage + below-detection fraction. Counted on the
  # runtime view (the rows the app and its exports use), which is what
  # verify_refresh_candidate.R reconciles; for a v5 bundle it equals the bundle.
  runtime_long <- canonicalize_runtime_water_units(bundle$swc_long)$data
  am <- runtime_long %>% group_by(analyte) %>%
    summarise(units = dplyr::first(units), n = dplyr::n(),
              n_sites = dplyr::n_distinct(site),
              n_below = sum(belowDetection), .groups = "drop") %>%
    arrange(desc(n))
  am$pct_below <- ifelse(is.finite(am$n) & am$n > 0, round(am$n_below / am$n, 4), NA_real_)
  dict_cb <- tibble::tibble(
    name = am$analyte, type = "numeric",
    units = ifelse(is.na(am$units) | !nzchar(am$units), "NA", am$units),
    allowed = ">= 0 typical",
    definition = sprintf("Analyte '%s': %d obs across %d sites; canonical unit shown",
                         am$analyte, am$n, am$n_sites),
    na_semantics = sprintf("%s below detection (kept, not substituted)",
                           ifelse(is.na(am$pct_below), "0%", paste0(round(100*am$pct_below), "%"))),
    section = "analyte_dictionary")

  cb <- dplyr::bind_rows(long_cb, dict_cb)
  hdr <- c(
    sprintf("# NEON Surface Water Chemistry codebook | version %s | product %s | built %s",
            codebook_version, bundle$built$product,
            substr(bundle$built$when, 1, 10)),
    "# section=tidy_long_export documents the in-app Tidy CSV columns (the keep-vector); section=analyte_dictionary documents every emitted analyte",
    "# units 'NA' = not applicable for schema rows; emitted analyte rows carry explicit reviewed targets")
  writeLines(hdr, out)
  suppressWarnings(suppressMessages(
    utils::write.table(cb, out, append = TRUE, sep = ",", row.names = FALSE,
                       col.names = TRUE, qmethod = "double")))
  invisible(cb)
}

# Write a pending bundle first, then preserve and verify the exact current bytes
# before promotion. A colliding or failed backup stops before the live file is
# touched; a failed promotion is restored from the verified backup.
save_bundle <- function(bundle, out = file.path("data", "neon_swc.rds"),
                        backup_time = Sys.time(), copy_file = file.copy) {
  if (!is.function(copy_file)) {
    stop("copy_file must be a function.", call. = FALSE)
  }
  out_dir <- dirname(out)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  pending <- tempfile(paste0(basename(out), ".pending-"), tmpdir = out_dir)
  on.exit(if (file.exists(pending)) unlink(pending), add = TRUE)
  saveRDS(bundle, pending)
  pending_md5 <- unname(tools::md5sum(pending))
  if (is.na(pending_md5)) {
    stop("Could not hash the pending bundle.", call. = FALSE)
  }

  backup <- NULL
  if (file.exists(out)) {
    backup <- sub(
      "[.]rds$", format(backup_time, "_%Y%m%d-%H%M%S.rds"), out
    )
    if (identical(backup, out) || file.exists(backup)) {
      stop(sprintf("Refusing colliding bundle backup: %s", backup),
           call. = FALSE)
    }
    current_md5 <- unname(tools::md5sum(out))
    if (is.na(current_md5)) {
      stop("Could not hash the current bundle before backup.", call. = FALSE)
    }
    copied <- copy_file(out, backup, overwrite = FALSE)
    if (!isTRUE(copied) || !file.exists(backup) ||
        !identical(unname(tools::md5sum(backup)), current_md5)) {
      if (file.exists(backup)) unlink(backup)
      stop(sprintf("Could not create an exact bundle backup: %s", backup),
           call. = FALSE)
    }
  }

  promoted <- copy_file(pending, out, overwrite = TRUE)
  promotion_ok <- isTRUE(promoted) && file.exists(out) &&
    identical(unname(tools::md5sum(out)), pending_md5)
  if (!promotion_ok) {
    restored <- !is.null(backup) && file.exists(backup) &&
      isTRUE(copy_file(backup, out, overwrite = TRUE)) &&
      identical(unname(tools::md5sum(out)),
                unname(tools::md5sum(backup)))
    stop(sprintf(
      "Bundle promotion failed; prior bytes restored: %s",
      if (restored) "yes" else "no"
    ), call. = FALSE)
  }
  invisible(out)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
