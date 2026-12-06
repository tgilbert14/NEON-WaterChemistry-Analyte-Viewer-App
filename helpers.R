#----------------------------------------------------------------------
# helpers.R  —  pure helpers for the NEON Analyte Viewer (sourced by app.R)
# Display names + units (Aquatics spec), CVD-safe colors, plotly/ggplot theme
# helpers, and the three real computations: correlation_table(), fit_lm(),
# predict_glm(). No Shiny reactivity here — everything takes plain data frames.
#----------------------------------------------------------------------
suppressWarnings(suppressMessages({
  # app.R loads the visualization stack before sourcing this file. Keeping this
  # shared layer's eager imports to its data-frame dependencies lets the
  # deterministic search/codebook builder reuse the scientific gates without
  # loading plotly/ggplot/lubridate merely to define functions.
  library(dplyr); library(tidyr)
}))
source(file.path("scripts", "water_unit_contract.R"))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
# Vectorized NA-coalesce: element-wise "a unless NA, else b" (b recycled). Used
# to apply a canonical-unit lookup while falling back to the original string for
# any unmapped element.
`%|na|%` <- function(a, b) { a <- as.character(a); b <- as.character(b); ifelse(is.na(a), b, a) }

## ---- Colors (Okabe-Ito CVD-safe; brand teal primary) ---------------------
# Desert-night creative system. The brand teal stays the primary line color, but
# the dark-mode chart surfaces (bg_d / fg_d / grid_d) now read the desert-night
# navy so charts re-theme with the page. The data palettes (SEASON_PAL, the map
# YlGnBu colorscale, the lolli reliable/grey) are CVD-safe and stay as-is.
COL <- list(
  main      = "#0E7C9B",   # main analyte (brand teal — primary line)
  secondary = "#D55E00",   # secondary analyte (Okabe-Ito vermillion)
  good      = "#2E8B6F",   # strong relationship
  warn      = "#C98A1E",   # caveat amber
  grid_l    = "rgba(0,0,0,.07)", grid_d = "rgba(255,255,255,.12)",
  bg_l = "#ffffff", bg_d = "#0c3350", fg_l = "#13242c", fg_d = "#e6f4fb"
)

## ---- PDF report palette (PRINTS ON WHITE PAPER — stays LIGHT) -------------
# The one-click site report (app.R output$dl_report) renders to a base pdf()
# device on white paper. It is DECOUPLED from the desert-night chart palette:
# reading the dark navy chart hexes here would print near-invisible on white.
# These are the LIGHT house hexes, kept legible on paper.
PG <- list(
  main      = "#0E7C9B",   # teal — same family, dark enough to read on white
  secondary = "#C44536",   # cardinal/terracotta accent for the second series
  ink       = "#13242c"
)
SEASON_PAL <- c(Winter = "#56B4E9", Spring = "#009E73", Summer = "#E69F00", Fall = "#CC79A7")

## ---- Analyte display metadata (corrected per Aquatics) --------------------
# code = the value in swc_long$analyte ; display = pretty name ; group for picker
ANALYTE_TBL <- tibble::tribble(
  ~code,                       ~display,                              ~group,         ~indicator,
  "specificConductanceField",  "Specific Conductance (field)",        "Physical",     "Total dissolved ionic strength",
  "specificConductance",       "Specific Conductance (lab)",          "Physical",     "Lab-measured ionic strength",
  "waterTemp",                 "Water Temperature (field)",           "Physical",     "Controls DO saturation & metabolism",
  "dissolvedOxygenField",      "Dissolved Oxygen (field)",            "Physical",     "Aquatic-life habitat indicator",
  "pH",                        "pH",                                  "Physical",     "Acid-base status",
  "ANC",                       "Acid Neutralizing Capacity (ANC)",    "Buffering",    "Buffering against acidification",
  "HCO3",                      "Bicarbonate (HCO₃⁻)",        "Buffering",    "Dominant alkalinity species",
  "CO3",                       "Carbonate (CO₃²⁻)",     "Buffering",    "Carbonate alkalinity (high pH)",
  "DIC",                       "Dissolved Inorganic Carbon (DIC)",    "Buffering",    "Carbonate system / productivity",
  "Ca",                        "Calcium (Ca²⁺)",             "Major ions",   "Hardness, carbonate geology",
  "Mg",                        "Magnesium (Mg²⁺)",           "Major ions",   "Hardness, dolomitic geology",
  "Na",                        "Sodium (Na⁺)",                    "Major ions",   "Salinity / road salt / weathering",
  "K",                         "Potassium (K⁺)",                  "Major ions",   "Weathering / agricultural signal",
  "Cl",                        "Chloride (Cl⁻)",                  "Major ions",   "Road salt / wastewater tracer",
  "SO4",                       "Sulfate (SO₄²⁻)",       "Major ions",   "Acid deposition / mineral / redox",
  "Br",                        "Bromide (Br⁻)",                   "Major ions",   "Evaporation / brine tracer",
  "F",                         "Fluoride (F⁻)",                   "Major ions",   "Geologic / anthropogenic anion",
  "Si",                        "Silica (Si)",                         "Major ions",   "Weathering; diatom growth",
  "NO3+NO2 - N",               "Nitrate + Nitrite (as N)",            "Nutrients",    "Oxidized dissolved inorganic N",
  "NO2 - N",                   "Nitrite (NO₂⁻ as N)",        "Nutrients",    "Nitrification intermediate",
  "NH4 - N",                   "Ammonium (NH₄⁺ as N)",       "Nutrients",    "Reduced inorganic N; sewage signal",
  "TN",                        "Total Nitrogen (TN)",                 "Nutrients",    "Nutrient-criterion N variable",
  "TDN",                       "Total Dissolved Nitrogen (TDN)",      "Nutrients",    "Dissolved organic + inorganic N",
  "Ortho - P",                 "Orthophosphate (PO₄ as P)",       "Nutrients",    "Bioavailable dissolved P (SRP)",
  "TP",                        "Total Phosphorus (TP)",               "Nutrients",    "Eutrophication / criterion variable",
  "TDP",                       "Total Dissolved Phosphorus (TDP)",    "Nutrients",    "Dissolved organic + inorganic P",
  "DOC",                       "Dissolved Organic Carbon (DOC)",      "Carbon/DOM",   "Organic-matter loading",
  "TOC",                       "Total Organic Carbon (TOC)",          "Carbon/DOM",   "Dissolved + particulate organic C",
  "UV Absorbance (254 nm)",    "UV Absorbance 254 nm",                "Carbon/DOM",   "Aromatic/colored DOM proxy (SUVA)",
  "UV Absorbance (250 nm)",    "UV Absorbance 250 nm",                "Carbon/DOM",   "Colored DOM proxy",
  "UV Absorbance (280 nm)",    "UV Absorbance 280 nm",                "Carbon/DOM",   "Aromatic DOM proxy",
  "Fe",                        "Iron (Fe)",                           "Metals",       "Redox-sensitive; low-DO signal",
  "Mn",                        "Manganese (Mn)",                      "Metals",       "Redox-sensitive; co-varies with Fe",
  "TDS",                       "Total Dissolved Solids (TDS)",        "Solids",       "Bulk dissolved-ion load",
  "TSS",                       "Total Suspended Solids (TSS)",        "Solids",       "Suspended sediment / turbidity proxy",
  "TSS - Dry Mass",            "Suspended Sediment Dry Mass",         "Solids",       "Gravimetric suspended sediment",
  "TPC",                       "Total Particulate Carbon (TPC)",      "Solids",       "Seston / suspended C",
  "TPN",                       "Total Particulate Nitrogen (TPN)",    "Solids",       "Particulate N (seston, algae)"
)

# NEON verbose unit string -> pretty symbol
UNIT_PRETTY <- c(
  milligramsPerLiter = "mg/L", microgramsPerLiter = "µg/L", microgram = "µg",
  microsiemensPerCentimeter = "µS/cm", milliequivalentsPerLiter = "meq/L",
  celsius = "°C", formazinNephelometricUnit = "FNU", quinineSulfateUnit = "QSU"
)

## ---- Canonical unit per analyte (review finding #3, units) ----------------
# The runtime first passes through canonicalize_runtime_water_units(): exact
# registered mismatch identities are quarantined and registered missing labels
# are filled only with an observed target label. Once that boundary succeeds,
# every retained row must already carry its explicit established target. The
# map below is therefore a validator/presentation lookup, never a modal guess.
canonical_units <- function(swc_long) {
  present <- unique(as.character(swc_long$analyte))
  unknown <- setdiff(present, names(WATER_ESTABLISHED_UNIT_TARGETS))
  if (length(unknown)) {
    stop(sprintf("Unregistered analyte(s) reached the runtime: %s",
                 paste(sort(unknown), collapse = ", ")), call. = FALSE)
  }
  expected <- unname(WATER_ESTABLISHED_UNIT_TARGETS[as.character(swc_long$analyte)])
  if (anyNA(swc_long$units) || any(!nzchar(swc_long$units)) ||
      !identical(as.character(swc_long$units), expected)) {
    stop("Runtime units differ from the explicit established targets.",
         call. = FALSE)
  }
  WATER_ESTABLISHED_UNIT_TARGETS[present]
}

# Reconcile the legacy or current bundle once at load. The same function is used
# by app.R and build_search_index.R, so the UI, exports, metadata, wide matrix,
# and search catalogue all exclude the identical audited mismatch rows.
apply_runtime_water_unit_contract <- function(bundle) {
  if (!is.list(bundle) || !is.data.frame(bundle$swc_long) ||
      !is.data.frame(bundle$sites_meta) || !is.list(bundle$built)) {
    stop("Runtime water bundle schema is invalid.", call. = FALSE)
  }
  result <- canonicalize_runtime_water_units(bundle$swc_long)
  bundle$swc_long <- result$data
  # Columns the v5 producer adds (2026-10 finish round): partialBelow (some but
  # not all replicates below detection) and release (the NEON release tag of the
  # row's site-month, or "PROVISIONAL"). A bundle from an earlier producer lacks
  # them; NA means "not recorded", never "no".
  if (!"partialBelow" %in% names(bundle$swc_long)) {
    bundle$swc_long$partialBelow <- rep(NA_integer_, nrow(bundle$swc_long))
  }
  if (!"release" %in% names(bundle$swc_long)) {
    bundle$swc_long$release <- rep(NA_character_, nrow(bundle$swc_long))
  }

  bundle$swc_wide <- bundle$swc_long |>
    dplyr::select(site, collectDate, analyte, value) |>
    tidyr::pivot_wider(names_from = analyte, values_from = value)
  bundle$analyte_meta <- bundle$swc_long |>
    dplyr::group_by(analyte) |>
    dplyr::summarise(
      units = dplyr::first(units), n = dplyr::n(),
      n_sites = dplyr::n_distinct(site),
      n_below = sum(belowDetection), source = dplyr::first(source),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(n))

  site_coverage <- bundle$swc_long |>
    dplyr::group_by(site) |>
    dplyr::summarise(
      n_obs = dplyr::n(), n_analytes = dplyr::n_distinct(analyte),
      first = min(collectDate), last = max(collectDate),
      n_dates = dplyr::n_distinct(collectDate), .groups = "drop"
    )
  static_site_meta <- bundle$sites_meta |>
    dplyr::select(-dplyr::any_of(c(
      "n_obs", "n_analytes", "first", "last", "n_dates"
    )))
  bundle$sites_meta <- static_site_meta |>
    dplyr::inner_join(site_coverage, by = "site")

  bundle$built$n_obs <- as.integer(nrow(bundle$swc_long))
  bundle$built$n_sites <- as.integer(dplyr::n_distinct(bundle$swc_long$site))
  bundle$built$n_analytes <- as.integer(dplyr::n_distinct(bundle$swc_long$analyte))
  bundle$built$n_below <- as.integer(sum(bundle$swc_long$belowDetection))
  bundle$built$runtime_unit_policy <- WATER_UNIT_POLICY
  bundle$built$n_runtime_unit_rows_excluded <-
    result$n_collapsed_rows_excluded
  bundle$built$n_runtime_unit_source_rows_excluded <-
    result$n_source_rows_excluded
  bundle$built$n_runtime_unit_labels_rewritten <-
    result$n_missing_labels_rewritten
  # identity-keyed value quarantine (USGS_NWQA Fe/Mn, NEON changeLog
  # 2026-04-21); a subset of the two exclusion counts above, surfaced so the
  # app and the index can report it on its own
  bundle$built$n_runtime_value_quarantine_rows_excluded <-
    result$n_value_quarantine_rows_excluded
  bundle$built$n_runtime_value_quarantine_source_rows_excluded <-
    result$n_value_quarantine_source_rows_excluded
  attr(bundle, "runtime_unit_exclusions") <- result$excluded
  bundle
}

## ---- Per-analyte plausibility gate (review finding #2, outlier QC) ---------
# A single impossible singleton (ANC = 927 meq/L at CARI, site median 0.73; Fe =
# 931 mg/L, median 0.011) must never drive a fit, an STL trend, the glm, or the
# map colorbar. plausibility_ceilings() learns a ceiling once at app load. A value
# is flagged implausible only when it clears BOTH guards — the review's
# "> p99.9 + a unit-sanity check":
#   (a) it exceeds the reference p99.9 quantile, AND
#   (b) it exceeds a generous multiple of the reference median (unit-sanity).
# Requiring BOTH gates a lone 1000×-median artifact in an otherwise tight
# distribution (ANC 927 dwarfs both its p99.9 and 50× its median).
#
# SITE-AWARE branch (review finding #2 fix): for high-cross-site-variance
# analytes (specific conductance, TDS, the major ions, ANC) a legitimately
# extreme site — a saline prairie pothole like PRPO — sits far above the
# CONTINENT-WIDE distribution yet is entirely real. A single global ceiling
# silently trimmed those genuine grabs against this file's own intent. So for
# HIVAR_ANALYTES the reference distribution is the SITE's own history, not the
# pooled one: PRPO's saline values are judged against PRPO, so they stay IN,
# while a true within-site artifact (a 1000× spike in an otherwise tight site
# record) is still gated. Low-variance analytes keep the pooled global ceiling.
HIVAR_ANALYTES <- c(
  "specificConductanceField", "specificConductance", "TDS",
  "ANC", "HCO3", "CO3", "DIC",
  "Ca", "Mg", "Na", "K", "Cl", "SO4", "Br", "F", "Si"
)
plausibility_ceilings <- function(swc_long, q = 0.999, sanity_mult = 50,
                                  site_q = 0.995, site_mult = 30, site_min_n = 8) {
  d <- dplyr::filter(swc_long, is.finite(value))
  # global (pooled) ceiling — applies to every analyte
  glob <- d |>
    dplyr::group_by(analyte) |>
    dplyr::summarise(
      .groups = "drop",
      med  = stats::median(value, na.rm = TRUE),
      p999 = stats::quantile(value, q, na.rm = TRUE, names = FALSE),
      sanity  = ifelse(is.finite(med) & med > 0, abs(med) * sanity_mult, Inf),
      ceiling = pmax(p999, sanity, na.rm = TRUE),
      scope = "analyte"
    )
  # per-site ceiling for the high-variance analytes only, where a site has
  # enough of its own observations to characterise its native range
  site <- d |>
    dplyr::filter(analyte %in% HIVAR_ANALYTES) |>
    dplyr::group_by(analyte, site) |>
    dplyr::filter(dplyr::n() >= site_min_n) |>
    dplyr::summarise(
      .groups = "drop",
      med  = stats::median(value, na.rm = TRUE),
      p999 = stats::quantile(value, site_q, na.rm = TRUE, names = FALSE),
      sanity  = ifelse(is.finite(med) & med > 0, abs(med) * site_mult, Inf),
      ceiling = pmax(p999, sanity, na.rm = TRUE),
      scope = "analyte_site"
    )
  list(global = glob, site = site)
}
# Named lookups for is_plausible(): the pooled ceiling per analyte, plus a
# per-(analyte|site) ceiling for the high-variance analytes.
ceiling_map <- function(ceil) {
  if (is.list(ceil) && !is.data.frame(ceil)) {
    list(global = setNames(ceil$global$ceiling, ceil$global$analyte),
         site   = setNames(ceil$site$ceiling,
                           paste(ceil$site$analyte, ceil$site$site, sep = "\r")))
  } else {
    # back-compat: a plain analyte->ceiling tibble
    list(global = setNames(ceil$ceiling, ceil$analyte), site = character(0))
  }
}
# Is each value plausible? TRUE = keep. For a high-variance analyte WITH a
# site-specific ceiling, judge against that site's own range; otherwise the
# pooled analyte ceiling. NA/non-finite -> keep (they drop from finite filters).
is_plausible <- function(value, analyte, ceil_map, site = NULL) {
  g <- ceil_map$global; s <- ceil_map$site
  a <- as.character(analyte)
  ceil <- unname(g[a])
  if (length(s) && !is.null(site)) {
    key <- paste(a, as.character(site), sep = "\r")
    site_ceil <- unname(s[key])
    ceil <- ifelse(!is.na(site_ceil), site_ceil, ceil)
  }
  ok <- !is.finite(value) | is.na(ceil) | (value <= ceil)
  ok[is.na(ok)] <- TRUE
  unname(ok & in_physical_range(value, a))
}

# Physical plausibility range for the field-probe analytes (audit 2026-10-18 P2).
# A data-derived ceiling can never fire on these (a stuck probe or a sign error
# sits inside the pooled quantiles) and it has no lower bound. A listed analyte
# is kept only when lo < value <= hi (lo <= value when lo_closed). Ions and lab
# analytes are not floored: a true zero or a tiny value is chemistry there.
PLAUSIBLE_RANGE <- tibble::tribble(
  ~analyte,                   ~lo,  ~hi, ~lo_closed, ~units,
  "specificConductanceField", 0.5,  Inf, FALSE,      "µS/cm",
  "specificConductance",      0.5,  Inf, FALSE,      "µS/cm",
  "dissolvedOxygenField",     0,    25,  TRUE,       "mg/L",
  "waterTemp",                -1,   40,  FALSE,      "°C"
)
# TRUE = inside the physical range (or analyte not listed, or value not finite).
in_physical_range <- function(value, analyte) {
  i  <- match(as.character(analyte), PLAUSIBLE_RANGE$analyte)
  lo <- PLAUSIBLE_RANGE$lo[i]; hi <- PLAUSIBLE_RANGE$hi[i]
  lc <- PLAUSIBLE_RANGE$lo_closed[i]
  above_lo <- ifelse(lc %in% TRUE, value >= lo, value > lo)
  ok <- is.na(i) | !is.finite(value) | (above_lo & value <= hi)
  ok[is.na(ok)] <- TRUE
  unname(ok)
}
# Site median that keeps blank-concentration non-detects (value NA, flagged
# below detection) in the count by ranking them below every reported value.
# NA when the middle of the record falls among them: the median is then below
# the detection limit and has no number. Search, its verifier and the map share it.
nd_median <- function(value, below) {
  v <- ifelse(is.na(value) & below %in% 1, -Inf, value)
  v <- v[!is.na(v)]
  if (!length(v)) return(NA_real_)
  m <- stats::median(v)
  if (is.finite(m)) m else NA_real_
}

# One plain-language sentence stating the gate exactly (export headers, report).
plausibility_rule_text <- function() {
  rng <- vapply(seq_len(nrow(PLAUSIBLE_RANGE)), function(i) {
    r <- PLAUSIBLE_RANGE[i, ]
    lo <- paste0(if (isTRUE(r$lo_closed)) ">= " else "> ", r$lo)
    paste0(analyte_display(r$analyte), " ", lo,
           if (is.finite(r$hi)) paste0(" and <= ", r$hi) else "", " ", r$units)
  }, character(1))
  paste0("a value is excluded from fits, trends, maps and search when it is above its analyte ceiling ",
         "(the larger of the pooled 99.9th percentile and 50x the pooled median; for conductance, TDS, ANC, ",
         "DIC and the major ions the site's own 99.5th percentile and 30x its median, once the site has 8 values) ",
         "or outside its physical range (kept only when ", paste(rng, collapse = "; "), ")")
}

## ---- Heavy-tail map colour scale (review finding #1, map washout) ---------
# A single saline site (PRPO specific conductance ~30x the median) on a RAW
# linear YlGnBu colorbar washes ~24/34 sites into the bottom bin. The suite
# COLOUR-SCALE STANDARD: for a heavy-tailed cross-site quantity, colour on
# log10 with the colorbar TICKING IN TRUE UNITS, and clamp the colour domain to
# robust quantiles (p5/p95) so one outlier can't floor everyone else. Bounded
# metrics (pH, %, richness) are passed through linear (clamp = FALSE) so we never
# log a thing that should not be logged.
#
# Returns a list the map trace consumes directly:
#   $z          numeric colour channel (log10(value) for heavy-tail, raw else)
#   $cmin/$cmax clamped colour-domain endpoints on the same channel
#   $tickvals   colorbar tick positions ON the colour channel
#   $ticktext   the same ticks printed in TRUE units (µS/cm, mg/L, …)
# `linear_codes` = analytes that must NOT be log-scaled (bounded/near-symmetric).
LINEAR_MAP_CODES <- c("pH", "waterTemp", "dissolvedOxygenField", "dissolvedOxygen")
map_colour_scale <- function(value, code = NULL, p_lo = 0.05, p_hi = 0.95) {
  v <- value[is.finite(value)]
  linear <- (!is.null(code) && code %in% LINEAR_MAP_CODES) || any(v <= 0, na.rm = TRUE)
  if (!length(v)) return(list(z = value, cmin = 0, cmax = 1, log = FALSE,
                              tickvals = c(0, 1), ticktext = c(0, 1)))
  if (linear || length(v) < 3) {
    qs <- stats::quantile(v, c(p_lo, p_hi), na.rm = TRUE, names = FALSE)
    cmin <- qs[1]; cmax <- qs[2]
    if (!is.finite(cmin) || !is.finite(cmax) || cmin == cmax) { cmin <- min(v); cmax <- max(v) }
    z <- pmin(pmax(value, cmin), cmax)
    ticks <- pretty(c(cmin, cmax), n = 5)
    ticks <- ticks[ticks >= cmin & ticks <= cmax]
    return(list(z = z, cmin = cmin, cmax = cmax, log = FALSE,
                tickvals = ticks, ticktext = signif(ticks, 3)))
  }
  # heavy-tail branch: work in log10, clamp domain to p5/p95
  lz   <- log10(value)
  qs   <- stats::quantile(log10(v), c(p_lo, p_hi), na.rm = TRUE, names = FALSE)
  cmin <- qs[1]; cmax <- qs[2]
  if (!is.finite(cmin) || !is.finite(cmax) || cmin == cmax) { cmin <- min(log10(v)); cmax <- max(log10(v)) }
  z <- pmin(pmax(lz, cmin), cmax)
  # ticks at "nice" true-unit values spanning the clamped log domain
  decades <- seq(floor(cmin), ceiling(cmax))
  cand <- as.numeric(outer(c(1, 2, 5), 10^decades))
  cand <- sort(unique(cand))
  cand <- cand[log10(cand) >= cmin & log10(cand) <= cmax]
  if (length(cand) < 2) cand <- signif(10^(pretty(c(cmin, cmax), n = 4)), 2)
  list(z = z, cmin = cmin, cmax = cmax, log = TRUE,
       tickvals = log10(cand), ticktext = formatC(cand, format = "fg", big.mark = ","))
}

analyte_display <- function(code) {
  d <- ANALYTE_TBL$display[match(code, ANALYTE_TBL$code)]
  ifelse(is.na(d), code, d)
}
# Vectorized: works for scalars AND whole columns (used inside plotly/ggplot formulas)
pretty_unit <- function(neon_unit, code = NULL) {
  nu <- as.character(neon_unit); nu[is.na(nu)] <- ""
  u  <- unname(UNIT_PRETTY[nu])                 # NA where no symbol known
  out <- ifelse(is.na(u), "", u)
  if (!is.null(code)) {
    cc <- as.character(code); cc[is.na(cc)] <- ""
    uv <- grepl("^UV Absorbance", cc)
    out[out == "" & uv] <- "abs/cm"             # pH and unknowns stay ""
  }
  out
}
axis_title <- function(code, neon_unit) {
  u <- pretty_unit(neon_unit, code)
  paste0(analyte_display(code), if (nzchar(u)) paste0("  (", u, ")") else "")
}

# Build grouped choices (named list of named vectors) for selectInput,
# restricted to codes actually present in `present_codes`.
analyte_choices <- function(present_codes) {
  tbl <- ANALYTE_TBL[ANALYTE_TBL$code %in% present_codes, ]
  # keep any present code not in the table (defensive) appended under "Other"
  extra <- setdiff(present_codes, ANALYTE_TBL$code)
  if (length(extra)) tbl <- bind_rows(tbl, tibble(code = extra, display = extra, group = "Other", indicator = ""))
  grp_order <- c("Physical","Buffering","Major ions","Nutrients","Carbon/DOM","Metals","Solids","Other")
  out <- list()
  for (g in grp_order) {
    sub <- tbl[tbl$group == g, ]
    if (!nrow(sub)) next
    v <- setNames(sub$code, sub$display)
    out[[g]] <- v
  }
  out
}

## ---- Scientifically grounded preset comparisons (Aquatics) ----------------
# Preset names are input values (selectInput sends them back), so they stay ASCII:
# under a C locale (manifest.json declares locale "C") R cannot hold a non-ASCII
# name as UTF-8, and a browser value like "a \u2194 b" would never match it.
PRESETS <- list(
  "Ionic strength vs buffering (flagship)" = c("specificConductanceField", "ANC"),
  "Ionic strength vs calcium"               = c("specificConductanceField", "Ca"),
  "Inorganic vs total dissolved N"             = c("TDN", "NO3+NO2 - N"),
  "Total vs bioavailable phosphorus"           = c("TP", "Ortho - P"),
  "DOM quantity vs quality (SUVA)"          = c("DOC", "UV Absorbance (254 nm)"),
  "Carbonate system (DIC vs ANC)"           = c("DIC", "ANC"),
  "Redox metals (iron vs manganese)"        = c("Fe", "Mn")
)
PRESET_REASON <- c(
  "Ionic strength vs buffering (flagship)" = "Specific conductance integrates all dissolved ions; in carbonate terrain it tracks ANC tightly, as at Sycamore Creek.",
  "Ionic strength vs calcium"               = "Conductance should rise with the dominant cation; calcium is a primary driver of ionic strength in most streams.",
  "Inorganic vs total dissolved N"             = "Nitrate+nitrite is the oxidized fraction within total dissolved N; the relationship shows how much of the N pool is inorganic.",
  "Total vs bioavailable phosphorus"           = "Orthophosphate (SRP) is the bioavailable fraction of total P; the ratio diagnoses dissolved-reactive vs particle-bound P.",
  "DOM quantity vs quality (SUVA)"          = "UV absorbance per unit DOC (SUVA) indexes aromaticity / terrestrial origin of organic matter (Weishaar et al. 2003).",
  "Carbonate system (DIC vs ANC)"           = "Dissolved inorganic carbon and acid neutralizing capacity are tied together by carbonate equilibria; NEON recommends estimating bicarbonate from either one.",
  "Redox metals (iron vs manganese)"        = "Fe and Mn are both mobilized under low-oxygen conditions; they co-vary in groundwater-fed and wetland-influenced streams."
)

season_of <- function(d) factor(c("Winter","Spring","Summer","Fall")[(lubridate::month(d) %% 12) %/% 3 + 1],
                                 levels = c("Winter","Spring","Summer","Fall"))

## ---- NEON provenance: release tags, DOIs, data notes ----------------------
# DP1.20093.001 release DOIs, from GET /api/v0/products/DP1.20093.001
# (releases[].productDoi.url), read 2026-10-22. config/neon-product-watch.json
# carries the same list for the refresh workflow's release watch, and a test
# keeps the two equal. A release tag missing here renders without a DOI, and the
# watch opens an issue to add it.
NEON_PRODUCT_NAME <- "Chemical properties of surface water"
NEON_RELEASE_DOI <- c(
  "RELEASE-2021" = "https://doi.org/10.48443/05k7-e011",
  "RELEASE-2022" = "https://doi.org/10.48443/tx4b-zx50",
  "RELEASE-2023" = "https://doi.org/10.48443/wf2d-h925",
  "RELEASE-2024" = "https://doi.org/10.48443/fdfd-d514",
  "RELEASE-2025" = "https://doi.org/10.48443/a8cf-fj36",
  "RELEASE-2026" = "https://doi.org/10.48443/7b2c-ga32"
)

# What a bundle records about NEON releases. The v5 producer writes
# built$neon_releases (columns release, n, first, last; one row per tag,
# "PROVISIONAL" included) and built$provisional_from (the first collectDate of a
# provisional row, or NA). Earlier bundles carry neither, so recorded = FALSE.
neon_release_info <- function(built) {
  rel <- built$neon_releases
  recorded <- is.data.frame(rel) && nrow(rel) > 0 && "release" %in% names(rel)
  tags <- if (recorded) as.character(rel$release) else character(0)
  released <- sort(unique(tags[!is.na(tags) & grepl("^RELEASE-[0-9]{4}$", tags)]))
  latest <- if (length(released)) released[length(released)] else NA_character_
  pf <- built$provisional_from
  pf <- if (length(pf) == 1 && !is.na(pf) && nzchar(as.character(pf))) as.character(pf) else NA_character_
  list(
    recorded = recorded,
    releases = released,
    latest = latest,
    doi = if (!is.na(latest) && latest %in% names(NEON_RELEASE_DOI))
      unname(NEON_RELEASE_DOI[latest]) else NA_character_,
    provisional_from = pf,
    n_provisional = if (recorded && "n" %in% names(rel))
      as.integer(sum(rel$n[tags %in% "PROVISIONAL"])) else NA_integer_
  )
}

# NEON's citation for this bundle, one plain-text sentence group per element.
neon_citation_lines <- function(built) {
  info <- neon_release_info(built)
  accessed <- substr(as.character(built$when %||% ""), 1, 10)
  page <- "https://data.neonscience.org/data-products/DP1.20093.001"
  out <- character(0)
  if (!is.na(info$latest)) {
    out <- c(out, sprintf(
      "NEON (National Ecological Observatory Network). %s (DP1.20093.001), %s. %sDataset accessed from %s on %s.",
      NEON_PRODUCT_NAME, info$latest,
      if (!is.na(info$doi)) paste0(info$doi, ". ") else "",
      paste0(page, "/", info$latest), accessed))
  }
  if (!is.na(info$provisional_from)) {
    out <- c(out, sprintf(
      "NEON (National Ecological Observatory Network). %s (DP1.20093.001), provisional data from %s onward. Dataset accessed from %s on %s. Provisional data have no DOI and can still change.",
      NEON_PRODUCT_NAME, info$provisional_from, page, accessed))
  }
  if (!isTRUE(info$recorded)) {
    out <- c(out, sprintf(
      "NEON (National Ecological Observatory Network). %s (DP1.20093.001). Dataset accessed from %s on %s. This bundle does not record release tags, so its most recent months may be provisional.",
      NEON_PRODUCT_NAME, page, accessed))
  }
  out
}

## ---- Sampling notes: one table for every dated note and era break ---------
# Each row is an entry from NEON's DP1.20093.001 change log (GET
# /api/v0/products/DP1.20093.001, changeLogs[]) or a fact measured on this
# bundle (id "bundle-..."). The time-axis marks, the correlation era flag, the
# map and search medians, the "How this site was sampled" modal, the PDF report
# and the CSV headers all read this table. Every change-log id has a matching
# disposition in config/neon-product-watch.json (tests/test_neon_product_watch.R).
#   site, analyte  "all", or codes separated by "|"
#   start, end     dates; end is NA for a change that persists
#   kind           design | gap | site | method
#   mark           line (dashed line at start) | band (start to end) | none
#   splits         TRUE for an era break: a correlation whose paired samples fall
#                  on both sides of it is greyed and labelled "spans the <label>"
#   median_after   TRUE: site medians on the map and in search use the samples
#                  from `start` on whenever the date window straddles it
#   label          at most 40 characters; text is one sentence of at most 30 words
SAMPLING_NOTES <- local({
  log_url <- "https://data.neonscience.org/data-products/DP1.20093.001"
  na_date <- as.Date(NA)
  tibble::tribble(
    ~id, ~site, ~analyte, ~start, ~end, ~kind, ~mark, ~splits, ~median_after, ~label, ~text, ~source_label, ~source_url,
    "37505", "all", "NO3+NO2 - N|NO2 - N|NH4 - N|Ortho - P|TP|TDP",
      as.Date("2019-07-01"), na_date, "method", "line", TRUE, TRUE,
      "Jul 2019 lab method change",
      "From July 2019 NEON froze nutrient samples and analyzed them with more sensitive methods, so detection limits for nitrate, nitrite, ammonium and orthophosphate fell 10 to 100 times.",
      "NEON change log 37505", log_url,
    "116804", "all", "Br|Cl|F",
      as.Date("2017-11-02"), as.Date("2023-10-17"), "method", "band", TRUE, FALSE,
      "Br, Cl, F read-high window",
      "NEON reports bromide, chloride and fluoride ran higher and more variable from 2017-11-02 to 2023-10-17, varying by site and laboratory; compare across that window with care.",
      "NEON change log 116804", log_url,
    "bundle-fe-mn-2023", "all", "Fe|Mn",
      as.Date("2023-11-01"), na_date, "method", "line", TRUE, FALSE,
      "Nov 2023 Fe, Mn detection-limit change",
      "From November 2023 most iron and manganese samples carry a measured value instead of a below-detection result, and below-detection iron reads near 0.004 mg/L, 8 times the earlier limit.",
      "Measured in this bundle", NA_character_,
    "bundle-tss-2023", "all", "TSS",
      as.Date("2023-11-01"), na_date, "method", "line", TRUE, FALSE,
      "Nov 2023 TSS detection-limit rise",
      "From November 2023 TSS below the detection limit is reported at 0.4 to 1 mg/L, against 0.05 mg/L or less before, and about half of samples fall below it.",
      "Measured in this bundle", NA_character_,
    "60906", "SYCA", "all",
      as.Date("2022-01-26"), na_date, "site", "line", TRUE, FALSE,
      "Jan 2022 study reach move",
      "NEON moved this study reach upstream in January 2022, so samples before and after the move come from different stretches of the creek.",
      "NEON change log 60906", log_url,
    "17910", "all", "all",
      as.Date("2020-03-23"), as.Date("2021-12-31"), "gap", "band", FALSE, FALSE,
      "2020 to 2021: COVID, fewer visits",
      "COVID-19 safety rules reduced or cancelled NEON sampling from March 2020 through 2021, so most records thin out in those years.",
      "NEON change log 17910", log_url,
    "68004", "OKSR|TOOK", "all",
      as.Date("2020-03-23"), as.Date("2022-12-31"), "gap", "band", FALSE, FALSE,
      "2020 to 2022: Toolik quarantine",
      "Quarantine rules at Toolik Field Station cut NEON's field visits from March 2020 through 2022, so this record has fewer samples in those years.",
      "NEON change log 68004", log_url,
    "68005", "BLDE", "all",
      as.Date("2022-06-12"), as.Date("2022-10-31"), "gap", "band", FALSE, FALSE,
      "2022: flood closure, no samples",
      "Flooding closed the roads into Yellowstone from June to October 2022, so no samples were collected here in that window.",
      "NEON change log 68005", log_url,
    "16402", "BARC|SUGG|CRAM|LIRO|PRLA|PRPO", "all",
      as.Date("2018-01-01"), na_date, "design", "line", FALSE, FALSE,
      "Inlet and outlet samples end",
      "Until 2018 NEON also sampled this lake's inlet and outlet, and this app averages those samples with the lake samples taken the same day.",
      "NEON change log 16402", log_url,
    "16403", "all", "ANC",
      as.Date("2018-01-01"), na_date, "design", "none", FALSE, FALSE,
      "Monthly ANC sampling from 2018",
      "NEON cut ANC sampling to monthly in 2018 (field titrations); this bundle's external-lab ANC continued at about 26 a year until 2020-03-19.",
      "NEON change log 16403", log_url,
    "bundle-lab-end", "all", "ANC|specificConductance|TSS - Dry Mass",
      as.Date("2020-03-19"), na_date, "design", "none", FALSE, FALSE,
      "Values end Mar 2020",
      "This bundle's external-lab values for ANC, lab specific conductance and TSS dry mass end in March 2020.",
      "Measured in this bundle", NA_character_,
    "37504", "all", "specificConductance|TSS - Dry Mass",
      as.Date("2021-03-23"), na_date, "design", "none", FALSE, FALSE,
      "External lab stopped in 2021",
      "NEON's external lab stopped reporting lab specific conductance and TSS dry mass in 2021; the field probe's specific conductance continues.",
      "NEON change log 37504", log_url
  )
})

# TRUE where a "|"-separated field is "all" or names any of `keys`.
.notes_match <- function(field, keys) {
  vapply(strsplit(field, "|", fixed = TRUE),
         function(x) identical(x, "all") || any(keys %in% x), logical(1))
}

# Rows of SAMPLING_NOTES for a site (or several), optionally limited to rows that
# concern any of `analytes` and to rows dated inside [from, to] (a persisting
# change counts when its start falls in the window). site = NULL keeps every
# site's rows; site = character(0) keeps only the rows for all sites.
sampling_notes_for <- function(site = NULL, analytes = NULL, from = NULL, to = NULL) {
  n <- SAMPLING_NOTES
  keep <- rep(TRUE, nrow(n))
  if (!is.null(site)) keep <- keep & .notes_match(n$site, site)
  if (!is.null(analytes)) keep <- keep & .notes_match(n$analyte, analytes)
  if (!is.null(from) && !is.null(to)) {
    last <- n$end; last[is.na(last)] <- n$start[is.na(last)]
    keep <- keep & n$start <= as.Date(to) & last >= as.Date(from)
  }
  n <- n[keep, , drop = FALSE]
  n[order(n$start), , drop = FALSE]
}

# One plain line per note, for CSV headers and the PDF: "Jul 2019 · <text> (<source>)".
sampling_note_lines <- function(notes) {
  if (is.null(notes) || !nrow(notes)) return(character(0))
  paste0(format(notes$start, "%b %Y"), " \u00b7 ", notes$text, " (", notes$source_label, ")")
}

# Labels of the era breaks (rows with splits = TRUE) that a set of sample dates
# crosses at `site` for any of `analytes`: dates on both sides of a line's start,
# or on both sides of either edge of a band. Ordered by date.
era_breaks_crossed <- function(site, analytes, dates) {
  dates <- as.Date(dates); dates <- dates[!is.na(dates)]
  if (length(dates) < 2) return(character(0))
  n <- sampling_notes_for(if (is.null(site)) character(0) else site, analytes)
  n <- n[n$splits, , drop = FALSE]
  if (!nrow(n)) return(character(0))
  lo <- min(dates); hi <- max(dates)
  hit <- (lo < n$start & hi >= n$start) |
    (!is.na(n$end) & lo <= n$end & hi > n$end)
  n$label[hit]
}
# "spans the <first>" plus a count of any others (flags, tiles, the report).
era_span_text <- function(labels) {
  if (!length(labels)) return(NA_character_)
  paste0("spans the ", labels[1],
         if (length(labels) > 1) sprintf(" (+%d more)", length(labels) - 1L) else "")
}

# The date from which site medians (map, search) use an analyte's samples: the
# start of its SAMPLING_NOTES row with median_after = TRUE, else NA.
median_era_start <- function(analyte) {
  n <- SAMPLING_NOTES[SAMPLING_NOTES$median_after & SAMPLING_NOTES$site == "all", , drop = FALSE]
  vapply(as.character(analyte), function(a) {
    s <- n$start[.notes_match(n$analyte, a)]
    if (length(s)) as.numeric(max(s)) else NA_real_
  }, numeric(1), USE.NAMES = FALSE) |> as.Date(origin = "1970-01-01")
}
# The date window site medians use: from the era start when [d1, d2] straddles it.
median_window <- function(analyte, d) {
  s <- median_era_start(analyte)[1]
  d <- as.Date(d)
  if (!is.na(s) && d[1] < s && d[2] >= s) c(s, d[2]) else d
}
# The note shown with a site median for an analyte whose medians start at an era.
MEDIAN_ERA_NOTE <- "Nutrient medians use samples from 2019-07-01 on; NEON's earlier method had detection limits 10 to 100 times higher."
MONTH_BALANCE_NOTE <- "Each calendar month weighted equally; NEON times about half of stream samples to flow events."

# Median of the monthly medians: each calendar month (pooled across years)
# weighted equally, so the months NEON samples most (flow events, snowmelt) do
# not outweigh the rest. Blank-concentration non-detects rank below every
# reported value, as in nd_median(); NA when the result falls among them.
mb_median <- function(value, below, dates) {
  v <- ifelse(is.na(value) & below %in% 1, -Inf, value)
  keep <- !is.na(v) & !is.na(dates)
  if (!any(keep)) return(NA_real_)
  mo <- as.integer(format(as.Date(dates[keep]), "%m"))
  m <- stats::median(vapply(split(v[keep], mo), stats::median, numeric(1)))
  if (is.finite(m)) m else NA_real_
}

# The marks one time chart draws for its sites and analytes within [d1, d2]: a
# line where a "line" row's start falls inside the window, a band over the part
# of a "band" row inside it. A gap band wholly inside another gap band that
# covers every charted site is dropped (OKSR's quarantine covers COVID). One row
# per mark: type, x0 and x1 (clipped to the window), start and end (the note's
# own dates), prefix, label and hover text. `prefix_site` names the site before
# a site-scoped label (the two-site chart).
time_marks <- function(site, codes, d1, d2, prefix_site = FALSE) {
  d1 <- as.Date(d1); d2 <- as.Date(d2)
  out <- data.frame(id = character(), type = character(), x0 = as.Date(character()),
                    x1 = as.Date(character()), start = as.Date(character()),
                    end = as.Date(character()), prefix = character(),
                    label = character(), text = character(),
                    stringsAsFactors = FALSE)
  if (length(d1) != 1 || length(d2) != 1 || anyNA(c(d1, d2)) || d2 <= d1) return(out)
  n <- sampling_notes_for(if (is.null(site)) character(0) else site, codes)
  n <- n[n$mark %in% c("line", "band"), , drop = FALSE]
  if (!nrow(n)) return(out)
  line_in <- n$mark == "line" & n$start > d1 & n$start <= d2
  band_in <- n$mark == "band" & n$start <= d2 & n$end >= d1
  n <- n[line_in | band_in, , drop = FALSE]
  if (!nrow(n)) return(out)
  covers_all <- .notes_match(n$site, "__none__") |
    vapply(strsplit(n$site, "|", fixed = TRUE), function(x) all(site %in% x), logical(1))
  gap <- n$kind == "gap" & n$mark == "band"
  inside <- vapply(seq_len(nrow(n)), function(i) {
    gap[i] && any(gap & covers_all & seq_len(nrow(n)) != i &
                    n$start <= n$start[i] & n$end >= n$end[i])
  }, logical(1))
  n <- n[!inside, , drop = FALSE]
  prefix <- rep("", nrow(n))
  if (isTRUE(prefix_site) && length(site) > 1) {
    scoped <- n$site != "all"
    prefix[scoped] <- vapply(which(scoped), function(i) {
      s <- intersect(site, strsplit(n$site[i], "|", fixed = TRUE)[[1]])
      paste0(paste(s, collapse = ", "), " \u00b7 ")
    }, character(1))
  }
  data.frame(id = n$id, type = n$mark,
             x0 = pmax(n$start, d1),
             x1 = as.Date(ifelse(n$mark == "band", pmin(n$end, d2), n$start), origin = "1970-01-01"),
             start = n$start, end = n$end, prefix = prefix,
             label = paste0(prefix, n$label), text = paste0(n$text, " (", n$source_label, ")"),
             stringsAsFactors = FALSE)
}

# The short tag a mark shows on a phone, where a 40-character label would cover
# the data: the month of a change ("Jul 2019"), the years of a band ("2020-21",
# with an en dash), "provisional"; the site prefix is kept. The full label then
# leads the hover text, and every note is listed in "How this site was sampled".
time_mark_tag <- function(m) {
  if (!nrow(m)) return(character(0))
  tag <- ifelse(m$type == "line", format(m$start, "%b %Y"), {
    y0 <- format(m$start, "%Y"); y1 <- format(m$end, "%Y")
    ifelse(is.na(m$end) | y0 == y1, y0, paste0(y0, "\u2013", substr(y1, 3, 4)))
  })
  tag[m$id == "provisional"] <- "provisional"
  paste0(m$prefix, tag)
}

# One layout call for every time-axis mark on a plotly chart, so the marks never
# overwrite each other (plotly replaces `shapes` wholesale): time_marks() for the
# charted sites and analytes (a thin dashed line per change, a light band per gap
# or window, each label carrying its one-sentence note as hover text) and a light
# band over NEON's provisional months (built$provisional_from). Labels close in
# time are stacked. A label sits right of its mark unless it would run past the
# plot's right edge (plotly widens the axis to fit an annotation, which squeezed
# the data on a phone); then it ends at its band's right edge, or at its line.
# On a phone (`narrow`) each mark shows its short tag
# (time_mark_tag) and the hover text starts with the full label.
add_time_context <- function(p, codes, d1, d2, built = NULL, site = NULL,
                             color = "#8a949c", prefix_site = FALSE, narrow = FALSE) {
  d1 <- as.Date(d1); d2 <- as.Date(d2)
  if (length(d1) != 1 || length(d2) != 1 || anyNA(c(d1, d2)) || d2 <= d1) return(p)
  m <- time_marks(site, codes, d1, d2, prefix_site)
  pf <- if (!is.null(built)) neon_release_info(built)$provisional_from else NA_character_
  if (!is.na(pf) && as.Date(pf) < d2) {
    m <- rbind(m, data.frame(id = "provisional", type = "band", x0 = max(as.Date(pf), d1), x1 = d2,
                             start = as.Date(pf), end = d2, prefix = "",
                             label = "provisional",
                             text = "NEON has not yet released these months; values can still change.",
                             stringsAsFactors = FALSE))
  }
  if (!nrow(m)) return(p)
  span <- as.numeric(d2 - d1)
  show <- if (isTRUE(narrow)) time_mark_tag(m) else m$label
  hover <- if (isTRUE(narrow)) paste0(m$label, ": ", m$text) else m$text
  # a label is about 6 px per character at 10 px; the plot area is at least ~700
  # px wide on a desktop (a half-width card) and ~250 px on a phone
  frac_per_char <- if (isTRUE(narrow)) 6 / 250 else 6 / 700
  # one annotation per mark, all along the top edge (the bottom edge carries the
  # rug of blank non-detects); a label that would overlap an earlier one drops
  # one 14 px step
  place <- function(idx, top) {
    level_end <- numeric(0)
    lapply(idx, function(i) {
      pos <- as.numeric(m$x0[i] - d1) / span
      w <- nchar(show[i]) * frac_per_char
      at <- m$x0[i]
      right <- FALSE
      if (pos + w > 0.98) {
        # it would run past the right edge: end it at the band's right edge, so it
        # still sits over its band, or for a line at the line itself
        at_r <- if (m$type[i] == "band") m$x1[i] else m$x0[i]
        pos_r <- as.numeric(at_r - d1) / span
        if (pos_r - w >= 0) { right <- TRUE; at <- at_r; pos <- pos_r }
      }
      lo <- if (right) pos - w else pos
      hi <- if (right) pos else pos + w
      lev <- which(level_end + 2 * frac_per_char < lo)[1]   # two characters apart
      if (is.na(lev)) lev <- length(level_end) + 1L
      level_end[lev] <<- hi
      list(x = at, y = if (top) 1 else 0, xref = "x", yref = "paper",
           yshift = if (top) -14 * (lev - 1) else 14 * (lev - 1),
           text = show[i], hovertext = hover[i], showarrow = FALSE,
           xanchor = if (right) "right" else "left", yanchor = if (top) "top" else "bottom",
           xshift = if (right) -3 else 3, font = list(size = 10, color = color),
           hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#16243a", size = 12)))
    })
  }
  lines <- which(m$type == "line"); bands <- which(m$type == "band")
  shapes <- c(
    lapply(bands, function(i) list(
      type = "rect", xref = "x", yref = "paper", x0 = m$x0[i], x1 = m$x1[i], y0 = 0, y1 = 1,
      fillcolor = "rgba(138,148,156,0.12)", line = list(width = 0), layer = "below")),
    lapply(lines, function(i) list(
      type = "line", xref = "x", yref = "paper", x0 = m$x0[i], x1 = m$x0[i], y0 = 0, y1 = 1,
      line = list(color = color, width = 1.2, dash = "dash"))))
  notes <- place(order(m$x0), top = TRUE)
  plotly::layout(p, shapes = shapes, annotations = notes)
}

# Break a series' connecting line where a gap band (kind "gap") lies wholly
# between two consecutive samples: one row with y = NA is inserted there, which
# plotly draws as a break, so no line crosses a gap. `d` holds one series.
break_at_gaps <- function(d, site, codes, x = "collectDate", y = "value") {
  if (is.null(d) || nrow(d) < 2) return(d)
  g <- sampling_notes_for(site, codes)
  g <- g[g$kind == "gap" & !is.na(g$end), , drop = FALSE]
  if (!nrow(g)) return(d)
  d <- d[order(d[[x]]), , drop = FALSE]
  t <- as.Date(d[[x]])
  k <- which(vapply(seq_len(length(t) - 1L),
                    function(i) any(t[i] < g$start & t[i + 1L] > g$end), logical(1)))
  if (!length(k)) return(d)
  brk <- d[k, , drop = FALSE]
  brk[[y]] <- NA
  brk[[x]] <- t[k] + 1
  out <- dplyr::bind_rows(d, brk)
  out[order(out[[x]]), , drop = FALSE]
}

# HTML for one pinned card (www/pincards.js reads it from a point's customdata).
# `rows` is a named character vector: label -> value. Every string is escaped.
pin_card_html <- function(title, rows) {
  esc <- htmltools::htmlEscape
  cells <- paste0("<div class='wc-pin-r'><span class='wc-pin-k'>", esc(names(rows)),
                  "</span> <span class='wc-pin-v'>", esc(unname(rows)), "</span></div>",
                  collapse = "")
  paste0("<div class='wc-pin-card'><div class='wc-pin-t'>", esc(title), "</div>",
         cells, "</div>")
}

## ---- In-app sibling links (suite chrome) ---------------------------------
# The "Explore the NEON series" block surfaced in the About modal. Registry +
# live URLs mirror docs/index.html so the in-app links and the landing grid can
# never drift. Each sibling hyperlinks to its live github.io cover.
SIBLINGS <- tibble::tribble(
  ~name,                                ~url,                                                                  ~current,
  "Small Mammal Tracker",               "https://tgilbert14.github.io/NEON-Small-Mammal-Tracker-App/",         FALSE,
  "Plant Diversity",                    "https://tgilbert14.github.io/NEON-Plant-Diversity/",                  FALSE,
  "Breeding Birds",                     "https://tgilbert14.github.io/NEON-Breeding-Birds/",                   FALSE,
  "Plant Phenology",                    "https://tgilbert14.github.io/NEON-Plant-Phenology-Explorer/",         FALSE,
  "Vegetation Structure",               "https://tgilbert14.github.io/NEON-Vegetation-Structure-Explorer/",    FALSE,
  "Ground Beetle Tracker",              "https://tgilbert14.github.io/NEON-Ground-Beetle-Tracker/",            FALSE,
  "Water Chemistry Analyte Viewer",     "https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/", TRUE,
  "Mosquito Pulse",                     "https://tgilbert14.github.io/NEON-Mosquito-Pulse/",                   FALSE,
  "My Little Inverts",                  "https://tgilbert14.github.io/NEON-My-Little-Inverts/",                FALSE,
  "NEON Cross-Product Response Atlas",  "https://tgilbert14.github.io/NEON-Driver-Cascade/",                   FALSE
)
sibling_block <- function() {
  htmltools::tagList(
    htmltools::tags$hr(),
    htmltools::tags$p(htmltools::tags$b("Explore the NEON series"),
      htmltools::tags$span(class = "scope-note", .noWS = "before",
        ": other NEON explorers, each on a different measurement:")),
    htmltools::tags$div(
      style = "display:flex; flex-wrap:wrap; gap:.4rem .6rem; margin:.3rem 0 .2rem",
      lapply(seq_len(nrow(SIBLINGS)), function(i) {
        if (isTRUE(SIBLINGS$current[i]))
          htmltools::tags$span(class = "sibling-chip sibling-current", `aria-current` = "page",
            SIBLINGS$name[i], htmltools::tags$span(class = "visually-hidden", " (this app)"),
            htmltools::tags$span(class = "sibling-here", `aria-hidden` = "true", " · you are here"))
        else
          htmltools::tags$a(href = SIBLINGS$url[i], target = "_blank", rel = "noopener",
            class = "sibling-chip", SIBLINGS$name[i])
      }))
  )
}

## ---- Theme helpers -------------------------------------------------------
theme_neon <- function(base = 13) {
  ggplot2::theme_minimal(base_size = base, base_family = "Inter") +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(face = "bold", size = base + 2),
      plot.subtitle = ggplot2::element_text(color = "#5f6b7a", size = base - 2),
      plot.title.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#00000012"),  # hex+alpha: valid in both browser & PDF device
      axis.title    = ggplot2::element_text(color = "#3c4757"),
      legend.position = "bottom")
}

# `big = TRUE` (narrow / phone viewport) bumps font so chart text is legible on a phone.
# `title_width`: characters a ggplot title may run on desktop before it wraps
# (a half-width card fits fewer than the default)
plotly_theme <- function(p, mode = "light", big = FALSE, title_width = 70) {
  dark <- identical(mode, "dark")
  bg <- if (dark) COL$bg_d else COL$bg_l
  fg <- if (dark) COL$fg_d else COL$fg_l
  grid <- if (dark) COL$grid_d else COL$grid_l
  # tooltip: teal-edged dark glass on dark, clean white on light
  hl <- if (dark)
    list(font = list(size = if (big) 15 else 12, color = "#e6f4fb"),
         bgcolor = "rgba(4,17,30,.96)", bordercolor = "#34c6d8")
  else
    list(font = list(size = if (big) 15 else 12))
  p <- plotly::layout(p,
    paper_bgcolor = bg, plot_bgcolor = bg,
    font = list(family = "Inter", color = fg, size = if (big) 15 else 12),
    hoverlabel = hl,
    xaxis = list(gridcolor = grid, zerolinecolor = grid),
    yaxis = list(gridcolor = grid, zerolinecolor = grid))
  fit_gg_labels(p, big, title_width)
}

# Break a plotly label into lines of at most `width` characters: whole " · "
# segments first, words only inside a segment that is still too long. Returns
# the text (with <br>) and its line count. A label that already has breaks or
# carries tag attributes (a styled <span>) is returned unchanged.
#
# Every string here is handled as UTF-8 so the result is the same in any
# locale. Under LANG=C (the cold-boot smoke) a " · " typed in this file is
# unmarked while a title built in app.R is marked UTF-8, and strsplit() stops
# on the mix ("'split' string 1 is invalid UTF-8"); strwrap() would also turn
# a µ into "<c2><b5>". So the separator is built from its code point, the label
# is declared UTF-8 (our sources and data are UTF-8), and words are wrapped here.
wrap_plotly_label <- function(s, width) {
  keep <- list(text = s, lines = 1L)
  if (!is.character(s) || length(s) != 1L || is.na(s) || !is.finite(width)) return(keep)
  if (grepl("<[A-Za-z]+[[:space:]]", s) || grepl("<br|\n", s)) return(keep)
  bold <- grepl("^[[:space:]]*<b>", s) && grepl("</b>[[:space:]]*$", s)
  core <- trimws(gsub("^[[:space:]]*<b>|</b>[[:space:]]*$", "", s))
  if (Encoding(core) == "unknown") Encoding(core) <- "UTF-8"
  if (nchar(core) <= width) return(keep)
  sep <- paste0(" ", intToUtf8(0xB7), " ")
  out <- character(0)
  for (sg in strsplit(core, sep, fixed = TRUE)[[1]]) {
    k <- length(out)
    if (k && nchar(out[k]) + 3L + nchar(sg) <= width) out[k] <- paste(out[k], sg, sep = sep)
    else out <- c(out, wrap_words(sg, width))
  }
  txt <- paste(out, collapse = "<br>")
  list(text = if (bold) paste0("<b>", txt, "</b>") else txt, lines = length(out))
}

# Lines of at most `width` characters, broken at spaces (a longer word keeps a
# line of its own). Used instead of strwrap() for the locale reason above.
wrap_words <- function(s, width) {
  words <- strsplit(s, " ", fixed = TRUE)[[1]]
  words <- words[nzchar(words)]
  if (!length(words)) return(s)
  lines <- words[1]
  for (w in words[-1]) {
    k <- length(lines)
    if (nchar(lines[k]) + 1L + nchar(w) <= width) lines[k] <- paste(lines[k], w)
    else lines <- c(lines, w)
  }
  lines
}

# ggplotly copies the ggplot title and axis titles into a built layout at their
# print size, and plotly never wraps text: a long title ran off its card (the
# climatology "n = ..." was cut even on desktop) and long titles, axis titles
# and analyte labels ran off a phone. Size the title for a card, wrap what is
# too long (more of it on a phone, where the title also moves to the figure's
# left edge so it gets the full width), and give each added line room in the
# margin. On desktop the title stays over the plot area, clear of a long
# rotated y-axis title. plot_ly charts keep their titles in layout attributes,
# not here, and are left alone.
fit_gg_labels <- function(p, big = FALSE, title_width = 70) {
  L <- p$x$layout
  if (is.null(L) || is.null(L$margin)) return(p)
  m <- L$margin
  ttl <- L$title$text
  if (is.character(ttl) && length(ttl) == 1L && nzchar(trimws(ttl))) {
    size <- min(L$title$font$size %||% 17, if (big) 15 else 17)
    w <- wrap_plotly_label(ttl, if (big) 34 else title_width)
    p$x$layout$title$text <- w$text
    p$x$layout$title$font$size <- size
    if (big) {
      # touch screens show the modebar all the time: start the title below it
      p$x$layout$title$xref <- "container"
      p$x$layout$title$x <- 0
      p$x$layout$title$xanchor <- "left"
      p$x$layout$title$yref <- "container"
      p$x$layout$title$y <- 1
      p$x$layout$title$yanchor <- "top"
      p$x$layout$title$pad <- list(l = 10, t = 44)
      m$t <- 44 + w$lines * 1.3 * size + 8
    } else {
      m$t <- (m$t %||% 40) + (w$lines - 1L) * 1.25 * size
    }
  }
  if (big) for (ax in c("xaxis", "yaxis")) {
    at <- L[[ax]]$title$text
    if (is.character(at) && length(at) == 1L && nzchar(trimws(at))) {
      size <- min(L[[ax]]$title$font$size %||% 13, 13)
      w <- wrap_plotly_label(at, if (ax == "xaxis") 26 else 30)
      p$x$layout[[ax]]$title$text <- w$text
      p$x$layout[[ax]]$title$font$size <- size
      side <- if (ax == "xaxis") "b" else "l"
      m[[side]] <- (m[[side]] %||% 40) + (w$lines - 1L) * 1.25 * size
    }
    tk <- L[[ax]]$ticktext
    if (is.character(tk) && any(nchar(tk) > 20L)) {
      # long category labels (the correlation screen's analyte names)
      p$x$layout[[ax]]$ticktext <- vapply(tk, function(s) wrap_plotly_label(s, 20)$text, "",
                                          USE.NAMES = FALSE)
      p$x$layout[[ax]]$tickfont$size <- min(L[[ax]]$tickfont$size %||% 11, 11)
    } else if (is.character(tk) && length(tk) > 6L && all(tk %in% month.abb)) {
      p$x$layout[[ax]]$ticktext <- substr(tk, 1L, 1L)   # J F M ... D: twelve fit on a phone
    }
  }
  p$x$layout$margin <- m
  p
}

plotly_clean <- function(p, filename = "neon_analyte_chart") {
  plotly::config(p, displaylogo = FALSE, responsive = TRUE,
    modeBarButtonsToRemove = c("lasso2d","select2d","autoScale2d",
                               "hoverClosestCartesian","hoverCompareCartesian","toggleSpikelines"),
    toImageButtonOptions = list(format = "png", scale = 3, filename = filename))
}

# tiny sparkline for a value_box showcase (no axes, transparent, area fill)
spark <- function(x, y, col) {
  ok <- is.finite(y)
  if (sum(ok) < 2) return(NULL)
  plotly::plot_ly(x = x[ok], y = y[ok], type = "scatter", mode = "lines", height = 70,
                  line = list(color = col, width = 2, shape = "spline"),
                  fill = "tozeroy", fillcolor = paste0(col, "26"), hoverinfo = "skip") |>
    plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                   margin = list(l = 0, r = 0, t = 0, b = 0),
                   paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", showlegend = FALSE) |>
    plotly::config(displayModeBar = FALSE)
}

# Empty / error state as a real annotated plot (never a vanished validate())
plotly_message <- function(msg, mode = "light") {
  plot_ly() |>
    plotly::layout(
      annotations = list(text = msg, showarrow = FALSE,
                         font = list(size = 15, color = if (identical(mode,"dark")) "#9fb0bd" else "#8a94a6")),
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)) |>
    plotly_theme(mode)
}

safe_plotly <- function(expr, mode = "light") {
  tryCatch(force(expr), error = function(e) {
    # req()/validate()/frozen-input cancellations are Shiny control flow, not
    # render failures: let them through so the output simply waits, instead of
    # painting a "snag" over a view that is only mid-update.
    if (inherits(e, "shiny.silent.error")) stop(e)
    message("plot render error: ", conditionMessage(e))
    plotly_message("This view hit a snag. Nudge a control to reload.", mode)
  })
}

## ---- Real computations ---------------------------------------------------

# Method, detection-limit and site changes (the July 2019 nutrient method change
# among them) are rows of SAMPLING_NOTES with splits = TRUE; era_breaks_crossed()
# reads them for the charts, the correlation screen and the report.
# Does a series mix detection-limit eras? TRUE when one calendar year is >= 50%
# below detection while another is <= 10% (a DL regime change, e.g. Br), or the
# whole window is > 25% below detection. Then a fitted trend partly tracks the
# detection limit, not the water.
# A calendar year counts toward the era test only with >= min_n samples, so a
# lone below-DL sample in a thin year cannot flip the trend grey by itself.
bdl_mixes_eras <- function(dates, bdl, min_n = 6) {
  b <- !is.na(bdl) & bdl == 1
  if (!length(b)) return(FALSE)
  yr <- as.integer(format(dates, "%Y"))
  n_yr <- tapply(b, yr, length)
  sh <- tapply(b, yr, mean)[n_yr >= min_n]
  (length(sh) >= 2 && any(sh >= 0.50) && any(sh <= 0.10)) || mean(b) > 0.25
}

# Flag text for a heavily censored correlation row: name which member drives it.
censor_flag <- function(pb, pbm, pba, thresh = 0.25) {
  pct <- function(x) sprintf("%.0f%%", 100 * x)
  mh <- is.finite(pbm) & pbm >= thresh; ph <- is.finite(pba) & pba >= thresh
  ifelse(mh & ph, sprintf("censored (both %s / %s <DL)", pct(pbm), pct(pba)),
  ifelse(mh,      sprintf("censored (main %s <DL)", pct(pbm)),
  ifelse(ph,      sprintf("censored (partner %s <DL)", pct(pba)),
                  sprintf("censored (pair %s <DL)", pct(pb)))))
}

# Censored share of an analyte pair on its OWN matched samples in a site/window.
# `sl` is the long slice (site, collectDate, analyte, value, belowDetection);
# matched = dates where both A and B were sampled (a finite value or a
# below-detection row). A pair row is censored when either member is below
# detection. n here can exceed the fit's n once NA-valued non-detects exist;
# the share then describes the sampled pairs, not only the fitted ones.
# Returns list(n, share, pA, pB).
pair_censor_share <- function(sl, A, B) {
  empty <- list(n = 0L, share = NA_real_, pA = NA_real_, pB = NA_real_)
  if (is.null(sl) || !nrow(sl) || identical(A, B)) return(empty)
  # a date counts as sampled when the analyte has a finite value OR is a
  # below-detection row (post-2022 NDs carry value NA); so NA non-detects stay
  # in the censoring denominator even though they can enter no fit
  sampled <- is.finite(sl$value) | (!is.na(sl$belowDetection) & sl$belowDetection == 1)
  a <- sl[sl$analyte == A & sampled, c("collectDate", "belowDetection")]
  b <- sl[sl$analyte == B & sampled, c("collectDate", "belowDetection")]
  a <- a[!duplicated(a$collectDate), , drop = FALSE]
  b <- b[!duplicated(b$collectDate), , drop = FALSE]
  j <- merge(a, b, by = "collectDate", suffixes = c("_a", "_b"))
  if (!nrow(j)) return(empty)
  ba <- !is.na(j$belowDetection_a) & j$belowDetection_a == 1
  bb <- !is.na(j$belowDetection_b) & j$belowDetection_b == 1
  list(n = nrow(j), share = mean(ba | bb), pA = mean(ba), pB = mean(bb))
}
# One-clause note naming which member(s) are censored, or NULL under thresh.
pair_censor_note <- function(pc, A, B, thresh = 0.25) {
  if (is.null(pc) || !is.finite(pc$share) || pc$share < thresh) return(NULL)
  who <- c(if (is.finite(pc$pA) && pc$pA >= thresh) sprintf("%s %.0f%%", analyte_display(A), 100 * pc$pA),
           if (is.finite(pc$pB) && pc$pB >= thresh) sprintf("%s %.0f%%", analyte_display(B), 100 * pc$pB))
  lead <- if (length(who)) paste(who, collapse = " & ") else
    sprintf("%.0f%% of %s / %s pairs", 100 * pc$share, analyte_display(A), analyte_display(B))
  paste0(lead, " below detection in this window, exploratory only")
}

# Lag-1 autocorrelation of a time-ordered series (NA-safe, signed).
lag1_acf <- function(z) suppressWarnings(tryCatch({
  z <- z[is.finite(z)]
  if (length(z) < 4 || stats::sd(z) == 0) return(NA_real_)
  stats::acf(z, lag.max = 1, plot = FALSE)$acf[2]
}, error = function(e) NA_real_))
# Effective sample size of a correlation between two autocorrelated series:
# n * (1 - rx*ry) / (1 + rx*ry) when rx*ry > 0, else NA (no adjustment).
effective_n <- function(n, rx, ry) {
  k <- rx * ry
  ifelse(is.finite(k) & k > 0 & n > 3, n * (1 - k) / (1 + k), NA_real_)
}
# 95% interval for Spearman rho: Fisher z with the Bonett-Wright (2000) se
# sqrt((1 + rho^2/2) / (n_use - 3)), n_use = n_eff when finite, else n.
# NA unless n_use > 3 and n >= min_n. Returns list(lo, hi, n_use).
spearman_ci <- function(rho, n, n_eff = NA_real_, min_n = 8, level = 0.95) {
  n_use <- ifelse(is.finite(n_eff), n_eff, n)
  ok <- is.finite(rho) & is.finite(n_use) & n_use > 3 & n >= min_n
  se <- sqrt((1 + rho^2 / 2) / pmax(n_use - 3, 1e-9))
  zq <- stats::qnorm(1 - (1 - level) / 2)
  z  <- atanh(pmin(pmax(rho, -0.999999), 0.999999))
  list(lo = ifelse(ok, tanh(z - zq * se), NA_real_),
       hi = ifelse(ok, tanh(z + zq * se), NA_real_), n_use = n_use)
}

# Correlation of `main` vs every other numeric column of a per-site wide frame.
# Reports n (paired), Pearson r, Spearman rho, p-value of the chosen method,
# and an honesty flag. min_n is the reliability floor (default 8).
# censor_map (named analyte -> fraction below detection) + censor_thresh let the
# table down-weight heavily-censored analytes (Br 57%, Mn/Fe/F ~34-39% below DL):
# a Spearman/Pearson there is dominated by detection-limit ties, not chemistry
# (Helsel 2012), so those rows are marked heavy_censor and greyed like low-n.
# bdl_site (preferred; audit 2026-10-18 item 20): the SAME site/window as
# wide_site, pivoted from belowDetection (one row per collectDate). When given,
# the censored share is measured on the pair's own matched samples — a row is
# censored when EITHER member is below detection — so a site that is clean for
# an analyte the network censors heavily is not greyed, and vice versa. The
# network-wide censor_map is only the fallback when bdl_site is NULL.
# wide_site must keep its collectDate column for the bdl_site alignment
# (a Date column is non-numeric, so it never enters the screened analytes).
# site (effort audit 2026-12, D1): with collectDate present, a pair whose paired
# samples fall on both sides of an era break in SAMPLING_NOTES (for either
# analyte, or for the site) gets spans_era = TRUE and era = "spans the <label>":
# a step in both series at a method, detection-limit or site change makes a
# correlation of its own (WALK nitrite vs ammonium: rho 0.57 across July 2019,
# 0.00 before and 0.09 after). The app greys those rows; `reliable` keeps its
# n and censoring meaning, which the Predictor reads.
correlation_table <- function(wide_site, main, method = c("spearman","pearson"),
                              min_n = 8, censor_map = NULL, censor_thresh = 0.25,
                              bdl_site = NULL, site = NULL) {
  method <- match.arg(method)
  if (is.null(wide_site) || !main %in% names(wide_site)) return(NULL)
  m <- suppressWarnings(as.numeric(wide_site[[main]]))
  num <- names(wide_site)[vapply(wide_site, is.numeric, logical(1))]
  others <- setdiff(num, main)
  pct_bdl <- function(a) if (!is.null(censor_map) && a %in% names(censor_map)) unname(censor_map[a]) else NA_real_
  use_site_bdl <- !is.null(bdl_site) && "collectDate" %in% names(wide_site) &&
    "collectDate" %in% names(bdl_site)
  bidx <- if (use_site_bdl) match(wide_site$collectDate, bdl_site$collectDate) else NULL
  # per-row below-detection indicator aligned to wide_site (FALSE when unknown)
  bdl_col <- function(a) {
    if (!a %in% names(bdl_site)) return(rep(FALSE, nrow(wide_site)))
    v <- suppressWarnings(as.numeric(bdl_site[[a]]))[bidx]
    !is.na(v) & v == 1
  }
  bm_all <- if (use_site_bdl) bdl_col(main) else NULL
  ptest <- function(x, y, mth) suppressWarnings(tryCatch(stats::cor.test(x, y, method = mth)$p.value, error = function(e) NA_real_))
  # time order for the lag-1 ACFs (pivot_wider does not guarantee date order)
  ord <- if ("collectDate" %in% names(wide_site)) order(wide_site$collectDate) else seq_along(m)
  rows <- lapply(others, function(a) {
    y <- suppressWarnings(as.numeric(wide_site[[a]]))
    ok <- is.finite(m) & is.finite(y)
    n  <- sum(ok)
    pe <- if (n >= 4) suppressWarnings(stats::cor(m[ok], y[ok], method = "pearson"))  else NA_real_
    sp <- if (n >= 4) suppressWarnings(stats::cor(m[ok], y[ok], method = "spearman")) else NA_real_
    pp <- if (n >= 4) ptest(m[ok], y[ok], "pearson")  else NA_real_
    ps <- if (n >= 4) ptest(m[ok], y[ok], "spearman") else NA_real_
    ties <- n >= 4 && (any(duplicated(m[ok])) || any(duplicated(y[ok])))
    # signed lag-1 ACF of each member of the pair, on the paired dates in time order
    oo <- ord[ok[ord]]
    rx <- if (n >= 6) lag1_acf(m[oo]) else NA_real_
    ry <- if (n >= 6) lag1_acf(y[oo]) else NA_real_
    ac <- if (n >= 6) suppressWarnings(max(abs(c(rx, ry)), na.rm = TRUE)) else NA_real_
    if (!is.finite(ac)) ac <- NA_real_
    if (use_site_bdl) {
      # denominator = dates where BOTH analytes were sampled (finite value or a
      # below-detection row, so NA-valued non-detects count); numerator = either
      # member below detection on those dates
      ba_all <- bdl_col(a)
      both <- (is.finite(m) | bm_all) & (is.finite(y) | ba_all)
      if (any(both)) {
        bm <- bm_all[both]; ba <- ba_all[both]
        pb <- mean(bm | ba); pbm <- mean(bm); pba <- mean(ba)
      } else pb <- pbm <- pba <- NA_real_
    } else {
      pb <- pct_bdl(a); pbm <- pct_bdl(main); pba <- pct_bdl(a)
    }
    eras <- if ("collectDate" %in% names(wide_site))
      era_breaks_crossed(site, c(main, a), wide_site$collectDate[ok]) else character(0)
    tibble(code = a, display = analyte_display(a), n = n,
           pearson = pe, spearman = sp, p_pearson = pp, p_spearman = ps, ties = ties,
           acf1 = ac, acf_main = rx, acf_partner = ry,
           pct_below = pb, pct_below_main = pbm, pct_below_partner = pba,
           spans_era = length(eras) > 0, era = era_span_text(eras))
  })
  out <- bind_rows(rows)
  if (!nrow(out)) return(out)
  out$coef <- if (method == "spearman") out$spearman else out$pearson
  out$p    <- if (method == "spearman") out$p_spearman else out$p_pearson
  # Effective n for two autocorrelated series (audit 2026-10-18 P3):
  # n_eff = n * (1 - rx*ry) / (1 + rx*ry), rx and ry the signed lag-1 ACFs,
  # applied whenever rx*ry > 0 (no |ACF| cliff). The two-sided t-test p is
  # recomputed on n_eff and reported beside the raw p.
  out$n_eff <- effective_n(out$n, out$acf_main, out$acf_partner)
  out$p_eff <- with(out, {
    ne <- n_eff; r <- coef
    tval <- abs(r) * sqrt((ne - 2) / pmax(1e-9, 1 - r^2))
    p <- 2 * stats::pt(tval, df = pmax(1, ne - 2), lower.tail = FALSE)
    ifelse(is.finite(ne) & is.finite(r) & abs(r) < 1, pmin(1, p), NA_real_)
  })
  # 95% interval on Spearman rho (Fisher z, Bonett-Wright se) on n_eff when set
  ci <- spearman_ci(out$spearman, out$n, out$n_eff, min_n = min_n)
  out$rho_lo <- ci$lo; out$rho_hi <- ci$hi
  out <- out |> filter(n >= 4, is.finite(coef)) |>
    mutate(heavy_censor = is.finite(pct_below) & pct_below >= censor_thresh,
           # reliable drives the grey-out: a row is reliable only if it clears the
           # n floor AND isn't dominated by below-detection ties.
           reliable = n >= min_n & !heavy_censor,
           flag = dplyr::case_when(
             n < min_n            ~ sprintf("insufficient (n=%d)", n),
             heavy_censor & spans_era ~ paste0(censor_flag(pct_below, pct_below_main,
                                                    pct_below_partner, censor_thresh), "; ", era),
             heavy_censor         ~ censor_flag(pct_below, pct_below_main,
                                                    pct_below_partner, censor_thresh),
             spans_era            ~ era,
             coef >=  0.7         ~ "strong +",
             coef <= -0.7         ~ "strong −",
             abs(coef) >= 0.4     ~ "moderate",
             TRUE                 ~ "weak/none")) |>
    arrange(desc(abs(coef)))
  # Benjamini-Hochberg false-discovery q across the screened analytes (computed
  # on the active method's p, over the rows that survive the n filter).
  out$q_bh <- stats::p.adjust(out$p, method = "BH")
  out
}

# OLS fit of paired (x, y) with the stats a showcase should surface.
# If df carries collectDate, rows are time-ordered first so the lag-1 residual
# autocorrelation is meaningful (it's nonsense on arbitrary row order).
fit_lm <- function(df) {
  if (is.null(df)) return(NULL)
  # complete cases only: an NA-valued non-detect must not reach lm() (it would
  # be dropped silently there while n below still counted it)
  df <- df[is.finite(df$x) & is.finite(df$y), , drop = FALSE]
  if (nrow(df) < 3) return(NULL)
  if ("collectDate" %in% names(df)) df <- df[order(df$collectDate), , drop = FALSE]
  m  <- stats::lm(y ~ x, df)
  s  <- summary(m)
  dw <- tryCatch({ r <- stats::residuals(m); sum(diff(r)^2) / sum(r^2) }, error = function(e) NA_real_)
  ac <- tryCatch(stats::acf(stats::residuals(m), plot = FALSE)$acf[2], error = function(e) NA_real_)
  list(model = m,
       n = nrow(df),
       r2 = s$r.squared, adj_r2 = s$adj.r.squared,
       slope = stats::coef(m)[2], slope_se = s$coefficients[2, 2],
       intercept = stats::coef(m)[1],
       p = s$coefficients[2, 4],
       durbin_watson = dw, lag1_acf = ac)
}

# k-fold CV RMSE for a glm of `target ~ predictors` on a wide frame (base R).
kfold_rmse <- function(data, target, predictors, k = 10, reps = 5, seed = 42) {
  d <- data[, c(target, predictors), drop = FALSE]
  d <- d[stats::complete.cases(d), , drop = FALSE]
  null_rmse <- if (nrow(d) >= 2) sqrt(mean((d[[target]] - mean(d[[target]]))^2)) else NA_real_
  if (nrow(d) < (k + length(predictors) + 2)) return(list(rmse = NA_real_, n = nrow(d), null_rmse = null_rmse))
  set.seed(seed)
  form <- stats::as.formula(paste0("`", target, "` ~ ", paste(sprintf("`%s`", predictors), collapse = " + ")))
  errs <- c()
  for (r in seq_len(reps)) {
    folds <- sample(rep(seq_len(k), length.out = nrow(d)))
    for (i in seq_len(k)) {
      tr <- d[folds != i, , drop = FALSE]; te <- d[folds == i, , drop = FALSE]
      fit <- tryCatch(stats::glm(form, data = tr), error = function(e) NULL)
      if (is.null(fit)) next
      pr <- tryCatch(stats::predict(fit, te), error = function(e) rep(NA_real_, nrow(te)))
      errs <- c(errs, (te[[target]] - pr)^2)
    }
  }
  list(rmse = sqrt(mean(errs, na.rm = TRUE)), n = nrow(d), null_rmse = null_rmse)
}

## ---- This site's climate driver (R/climate.R, data/annual_signals.rds) -----
# The card on the Seasonal pattern tab. The yearly responses are swc_spc (field
# specific conductance) and swc_doc (DOC), one value per water year (October to
# September, named by the year it ends in) from data/annual_signals.rds; the
# weather is each site's own Daymet pixel in data/climate_aquatic.rds. The
# driver comes from data/driver_priors.csv, never from a search over drivers.
# These take the loaded layer `b` (climate_load()) and the feed as arguments, so
# the tests run them without Shiny; app.R wires them to the selected site.
DRV_RESPONSES <- c(swc_spc = "specificConductanceField", swc_doc = "DOC")
DRV_WORDS <- list(
  swc_spc = c(noun = "Specific conductance", plural = "specific conductance", short = "Conductance",
              chip = "Yearly conductance",
              axis = paste0("Specific conductance (", intToUtf8(0xB5), "S/cm)"), unit = paste0(intToUtf8(0xB5), "S/cm")),
  swc_doc = c(noun = "Dissolved organic carbon", plural = "dissolved organic carbon", short = "DOC",
              chip = "Yearly DOC",
              axis = "Dissolved organic carbon (mg/L)", unit = "mg/L"))

# Text from R/climate.R is UTF-8. Sourced under LANG=C (the cold-boot smoke),
# its literals are unmarked and htmltools prints a minus sign as "<e2><88><92>",
# so valid unmarked strings are declared UTF-8 before they reach the page (the
# same reasoning as wrap_plotly_label()). Lists and data frames are walked.
clim_utf8 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, clim_utf8); return(x) }
  if (is.list(x)) return(lapply(x, clim_utf8))
  if (!is.character(x)) return(x)
  u <- !is.na(x) & Encoding(x) == "unknown" & validUTF8(x)
  if (any(u)) Encoding(x)[u] <- "UTF-8"
  x
}

# The responses the card offers at a site, conductance first: each one with a
# stated main driver. Where neither has one, conductance alone, whose card says
# that no driver is stated and what it waits for. Two responses get a switch.
drv_responses <- function(b, site) {
  if (is.null(b) || length(site) != 1L || is.na(site)) return(character(0))
  st <- tryCatch(climate_setting(b, site), error = function(e) NULL)
  if (is.null(st)) return(character(0))
  has_lead <- vapply(names(DRV_RESPONSES), function(r) {
    p <- tryCatch(climate_priors_for(b, site, r), error = function(e) NULL)
    !is.null(p) && any(p$tier == "lead")
  }, logical(1))
  if (any(has_lead)) names(DRV_RESPONSES)[has_lead] else "swc_spc"
}

# Which offered response the card opens on: the analyte on screen when it has a
# card at this site, otherwise conductance (or the one response a site offers).
drv_default_response <- function(offered, analyte = NULL) {
  if (!length(offered)) return(NULL)
  on_screen <- names(DRV_RESPONSES)[DRV_RESPONSES %in% analyte]
  if (length(on_screen) && on_screen[[1]] %in% offered) on_screen[[1]] else offered[[1]]
}

# One site's rows of the feed for one response, oldest water year first.
drv_feed_rows <- function(feed, site, response) {
  if (is.null(feed)) return(NULL)
  f <- feed[feed$site == site & feed$signal == response, , drop = FALSE]
  if (nrow(f)) f[order(f$year), , drop = FALSE] else NULL
}

# The detail's lists of water years, one "2019: <note>." line each: the years
# left out of the test (left_out = TRUE; the note says why: too few months,
# mostly below detection, or an earlier design era), or the tested years that
# carry a note (left_out = FALSE).
drv_year_notes <- function(feed, site, response, left_out) {
  f <- drv_feed_rows(feed, site, response)
  if (is.null(f)) return(character(0))
  f <- f[f$thin == left_out & nzchar(f$note), , drop = FALSE]
  clim_utf8(sprintf("%d: %s.", f$year, sub("\\.$", "", f$note)))
}

# The stated test: thin water years and undefined values are left out.
drv_test <- function(b, feed, site, response) {
  if (is.null(b)) return(NULL)
  f <- drv_feed_rows(feed, site, response)
  y <- if (is.null(f)) data.frame(year = integer(), value = numeric())
       else f[!f$thin & is.finite(f$value), c("year", "value"), drop = FALSE]
  tryCatch(climate_driver_test(b, site, response, y), error = function(e) NULL)
}

# The card's lines (setting, driver, caveat, tier, and pixel_caveat where the
# layer returns one), in UTF-8.
drv_lines <- function(test, response) {
  w <- DRV_WORDS[[response]]
  clim_utf8(climate_card_lines(test, w[["noun"]], w[["plural"]]))
}

# What a card with no stated driver waits for, for the detail window: the
# card's own sentence, built the same way from the table's waiting_for
# ("Waiting for NEON discharge and storm dates."). NULL when the card has a
# stated driver or the table gives no wait. A site's own lead can stand over a
# setting's no-driver row (CRAM's DOC), so the test's none row alone does not
# make a no-driver card: as in climate_card_lines(), a lead link decides.
drv_none_wait <- function(test) {
  if (!is.null(test$links) && any(test$links$role %in% "lead")) return(NULL)
  nn <- test$none
  wait <- if (is.null(nn)) NULL else nn$waiting_for %||% NULL
  if (is.null(wait) || !nzchar(wait[[1]])) return(NULL)
  clim_utf8(sprintf("Waiting for %s.", sub("\\.$", "", wait[[1]])))
}

# Every water year with a value paired with the expected main driver, thin ones
# included and marked (the scatter draws them hollow; the test never sees them).
# NULL when the card states no driver or no year pairs yet.
drv_pairs <- function(b, feed, site, response, test) {
  if (is.null(b) || is.null(test) || is.null(test$links)) return(NULL)
  L <- test$links[test$links$role == "lead", , drop = FALSE]
  f <- drv_feed_rows(feed, site, response)
  if (!nrow(L) || is.null(f)) return(NULL)
  f <- f[is.finite(f$value), , drop = FALSE]
  m <- climate_pairs(climate_driver_series(b, site, L$driver[1]), f[, c("year", "value")], L$lag[1])
  if (!nrow(m)) return(NULL)
  i <- match(m$response_year, f$year)
  m$thin <- f$thin[i]; m$note <- f$note[i]
  list(m = m, L = clim_utf8(L[1, , drop = FALSE]),
       unit = clim_utf8(climate_driver_words(b, site, L$driver[1])$unit))
}

# Where the year labels of a small scatter go: the side of each point with the
# least overlap with labels already placed and with other points.
# from NEON-Small-Mammal-Tracker-App@85effcc R/helpers.R
label_positions <- function(x, y, w = 0.13, h = 0.09) {
  n <- length(x); if (!n) return(character(0))
  nx <- (x - min(x)) / max(diff(range(x)), 1e-9); ny <- (y - min(y)) / max(diff(range(y)), 1e-9)
  side <- c("top center", "bottom center", "middle right", "middle left")
  off <- list(c(0, h), c(0, -h), c(w / 2 + 0.03, 0), c(-w / 2 - 0.03, 0))
  th <- 0.8 * h
  hit <- function(cx, cy, bx, by, bw = w, bh = th) abs(cx - bx) < (w + bw) / 2 & abs(cy - by) < (th + bh) / 2
  out <- character(n); lx <- ly <- rep(NA_real_, n)
  for (i in order(-ny, nx)) {
    cost <- vapply(seq_along(side), function(k) {
      cx <- nx[i] + off[[k]][1]; cy <- ny[i] + off[[k]][2]
      placed <- which(!is.na(lx))
      sum(hit(cx, cy, lx[placed], ly[placed])) + sum(hit(cx, cy, nx[-i], ny[-i], 0.03, 0.05)) +
        (cx < -0.02 || cx > 1.02) + 0.01 * (k - 1)
    }, numeric(1))
    k <- which.min(cost); out[i] <- side[k]; lx[i] <- nx[i] + off[[k]][1]; ly[i] <- ny[i] + off[[k]][2]
  }
  out
}
