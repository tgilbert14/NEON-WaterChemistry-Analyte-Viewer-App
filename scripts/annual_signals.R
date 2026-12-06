# ===========================================================================
# annual_signals.R: the yearly water-chemistry signals behind the app's climate
# driver card, which the NEON Cross-Product Response Atlas can also read:
# data/annual_signals.rds, contract neon-annual-signals-v1.
#
# Sourced by scripts/build_annual_signals.R, which writes the feed, and by
# tests/test_annual_signals.R. The app does not source this file; it reads the
# built feed. Source helpers.R first: the feed starts from the rows the app
# reads (the runtime unit contract and the plausibility gate) and names the
# dated notes in SAMPLING_NOTES.
#
# One row per site, water year and signal:
#   swc_spc  field specific conductance (specificConductanceField), uS/cm
#   swc_doc  dissolved organic carbon (DOC), mg/L
# year    the water year, October to September, named by the year it ends in:
#         water year 2020 runs from October 2019 to September 2020. A water
#         year that has not ended by the bundle's data_through has no row.
# value   the median of the water year's monthly medians, so each sampled month
#         counts once and the extra samples NEON times to high flows do not
#         outweigh the rest. A blank-concentration non-detect ranks below every
#         reported value (as in the app's site medians); nothing is substituted.
#         NA only when the median falls among those non-detects.
# effort  months of the water year with a sample of that analyte.
# thin    TRUE when the year is left out of the climate test: fewer months were
#         sampled than three quarters of the site's usual count, rounded up; at
#         least half of the monthly medians are below the detection limit (a
#         month is below detection when at least half its samples are); or the
#         year comes from an earlier design era (ANNUAL_SIGNALS_ERAS). A thin
#         year keeps its value and is drawn.
# note    why a year is thin (the note says which reason), and any dated note
#         (SAMPLING_NOTES) that starts in that water year, or a sampling gap that
#         overlaps a year short of sampled months; "" otherwise.
# The site's usual count is the median number of calendar months with any
# sample (any analyte, gated or not: effort counts visits, not values) per
# calendar year over 2018 to 2025 without 2020, as in the design note
# (effort-audit/drivers-water.md): 12 months need 9, 8 need 6, 6 need 5.
# ===========================================================================

ANNUAL_SIGNALS_CONTRACT <- "neon-annual-signals-v1"
ANNUAL_SIGNALS_PRODUCT <- "DP1.20093.001"
ANNUAL_SIGNALS_COLS <- c(site = "character", year = "integer", signal = "character",
                         value = "numeric", unit = "character", effort = "numeric",
                         effort_unit = "character", thin = "logical", note = "character")
ANNUAL_SIGNALS_ANALYTE <- c(swc_spc = "specificConductanceField", swc_doc = "DOC")
ANNUAL_SIGNALS_UNITS <- c(
  swc_spc = "\u00b5S/cm, median of the monthly medians over the water year, October to September",
  swc_doc = "mg/L, median of the monthly medians over the water year, October to September")
ANNUAL_SIGNALS_EFFORT_UNIT <- "sampled months"
ANNUAL_SIGNALS_TEXT <- c(
  swc_spc = paste0(
    "Field specific conductance: the median of the monthly medians over each water year ",
    "(October to September, named by the year it ends in), so each sampled month counts once ",
    "and the extra samples NEON times to high flows do not outweigh the rest; values the app ",
    "leaves out as implausible are left out here too; axis label: specific conductance (\u00b5S/cm)."),
  swc_doc = paste0(
    "Dissolved organic carbon: the median of the monthly medians over each water year ",
    "(October to September, named by the year it ends in), so each sampled month counts once; ",
    "a below-detection result with no value ranks below every reported value; values the app ",
    "leaves out as implausible are left out here too; axis label: dissolved organic carbon (mg/L)."))
# the calendar years that set a site's usual count of sampled months
ANNUAL_SIGNALS_USUAL_YEARS <- setdiff(2018:2025, 2020L)
ANNUAL_SIGNALS_THIN_SHARE <- 0.75
# value and effort are rounded to 6 places, the contract's rule
ANNUAL_SIGNALS_DIGITS <- 6L

# The design eras. A card tests within one design era: a water year from before
# a documented design change that alters the yearly number is thin, and its note
# gives the reason. One row per site:
#   last_wy  the last water year of the earlier era: the water year the change
#            falls in, whose months mix the two designs
#   reason   the note on a year left out; the year the change falls in reads
#            "partly <reason>"
#   id       the change's row in SAMPLING_NOTES (helpers.R), which dates it
# A water year up to last_wy is left out only when it has a sample of the
# response from before the change, so a year sampled wholly under the later
# design stays in. tests/test_annual_signals.R checks each row against
# SAMPLING_NOTES and the bundle:
#   60906  SYCA's study reach moved upstream on 2022-01-26, so its water before
#          and after comes from different stretches of the creek.
#   16402  Until 2018 NEON also sampled six lakes' inlets and outlets, and the
#          app averages those samples with the lake's from the same day: for
#          conductance and DOC alike, the samples behind each sampling day fall
#          from about 2.4 to 3.8 before 2018 to 1.0 to 2.1 after. TOOK is not
#          in the change log, and its count does not fall.
ANNUAL_SIGNALS_ERAS <- data.frame(
  site = c("SYCA", "BARC", "CRAM", "LIRO", "PRLA", "PRPO", "SUGG"),
  last_wy = c(2022L, rep(2018L, 6L)),
  reason = c("before the reach move of January 2022",
             rep("while inlet and outlet samples were still pooled with the lake's", 6L)),
  id = c("60906", rep("16402", 6L)),
  stringsAsFactors = FALSE)

annual_signals_thin_rule <- function()
  paste0("A water year is thin, and left out of the climate test, when fewer of its months were ",
         "sampled than three quarters of the site's usual count, rounded up (the median months ",
         "sampled per calendar year over 2018 to 2025 without 2020: 12 months need 9, 8 need 6, ",
         "6 need 5), when at least half of its monthly medians are below the detection limit, or ",
         "when it comes from an earlier design: at SYCA before the study reach moved upstream in ",
         "January 2022, and at six lakes while inlet and outlet samples were still pooled with the ",
         "lake's, through water year 2018. The note on each year says which. A thin year keeps ",
         "its value and is drawn.")

# The design era row for a site, with the date of its change from SAMPLING_NOTES;
# NULL at a site with no documented design change.
annual_signals_era <- function(site) {
  e <- ANNUAL_SIGNALS_ERAS[ANNUAL_SIGNALS_ERAS$site == site, , drop = FALSE]
  if (!nrow(e)) return(NULL)
  if (nrow(e) > 1L) stop(sprintf("ANNUAL_SIGNALS_ERAS has more than one row for %s", site), call. = FALSE)
  start <- SAMPLING_NOTES$start[SAMPLING_NOTES$id == e$id]
  if (length(start) != 1L || is.na(start))
    stop(sprintf("ANNUAL_SIGNALS_ERAS names change %s for %s, which is not one dated row of SAMPLING_NOTES",
                 e$id, site), call. = FALSE)
  list(last_wy = e$last_wy, reason = e$reason, id = e$id, start = start)
}

annual_signals_empty <- function()
  data.frame(site = character(), year = integer(), signal = character(), value = numeric(),
             unit = character(), effort = numeric(), effort_unit = character(),
             thin = logical(), note = character(), stringsAsFactors = FALSE)

# The water year of each date: October to December belong to the next year.
water_year <- function(d) {
  d <- as.Date(d)
  as.integer(format(d, "%Y")) + as.integer(as.integer(format(d, "%m")) >= 10L)
}

# The rows the app reads: the runtime unit contract, units reasserted, and the
# plausibility gate learned over the whole long frame (app.R, data block).
annual_signals_rows <- function(bundle) {
  D <- apply_runtime_water_unit_contract(bundle)
  L <- D$swc_long
  canon <- canonical_units(L)
  ceil <- ceiling_map(plausibility_ceilings(L))
  L$units <- unname(canon[L$analyte]) %|na|% L$units
  L$implausible <- !is_plausible(L$value, L$analyte, ceil, site = L$site)
  list(long = L, built = D$built)
}

# Each site's usual count of sampled months and the count a water year needs.
annual_signals_usual_months <- function(L) {
  yr <- as.integer(format(L$collectDate, "%Y"))
  mo <- as.integer(format(L$collectDate, "%m"))
  visits <- unique(data.frame(site = as.character(L$site), year = yr, month = mo,
                              stringsAsFactors = FALSE))
  one <- function(v) {
    use <- v[v$year %in% ANNUAL_SIGNALS_USUAL_YEARS, , drop = FALSE]
    # a site with no sample in those years uses every year it has
    if (!nrow(use)) use <- v
    stats::median(as.numeric(table(use$year)))
  }
  sites <- sort(unique(visits$site), method = "radix")
  usual <- vapply(sites, function(s) one(visits[visits$site == s, , drop = FALSE]), numeric(1))
  data.frame(site = sites, usual = unname(usual),
             need = as.integer(ceiling(ANNUAL_SIGNALS_THIN_SHARE * unname(usual))),
             stringsAsFactors = FALSE)
}

# The labels of the dated notes for one row: a design, site or method change
# that starts in the water year, and, in a year short of sampled months, a
# sampling gap that overlaps it. `skip` leaves out the change a design era
# already names (ANNUAL_SIGNALS_ERAS).
annual_signals_notes <- function(site, analyte, wy, short, skip = character(0)) {
  n <- sampling_notes_for(site, analytes = analyte)
  n <- n[!n$id %in% skip, , drop = FALSE]
  if (!nrow(n)) return(character(0))
  wy0 <- as.Date(sprintf("%d-10-01", wy - 1L)); wy1 <- as.Date(sprintf("%d-09-30", wy))
  starts <- n$kind %in% c("design", "site", "method") & water_year(n$start) == wy
  gap <- short & n$kind == "gap" & n$start <= wy1 & (is.na(n$end) | n$end >= wy0)
  n$label[starts | gap]
}

# One signal at one site: a row per water year that has ended by `through`.
annual_signals_one <- function(rows, site, signal, need, usual, through) {
  analyte <- ANNUAL_SIGNALS_ANALYTE[[signal]]
  a <- rows[rows$site == site & rows$analyte == analyte & !rows$implausible &
              (is.finite(rows$value) | rows$belowDetection %in% 1L), , drop = FALSE]
  if (!nrow(a)) return(annual_signals_empty())
  a$wy <- water_year(a$collectDate)
  a$month <- as.integer(format(a$collectDate, "%m"))
  a <- a[as.Date(sprintf("%d-09-30", a$wy)) <= through, , drop = FALSE]
  if (!nrow(a)) return(annual_signals_empty())
  # a blank-concentration non-detect ranks below every reported value
  a$v <- ifelse(is.na(a$value) & a$belowDetection %in% 1L, -Inf, a$value)
  era <- annual_signals_era(site)
  out <- lapply(split(a, a$wy), function(x) {
    by_month <- split(x, x$month)
    med <- vapply(by_month, function(m) stats::median(m$v), numeric(1))
    bdl <- vapply(by_month, function(m) mean(m$belowDetection %in% 1L) >= 0.5, logical(1))
    months <- length(by_month)
    value <- stats::median(med)
    below <- mean(bdl) >= 0.5
    short <- months < need
    # an earlier design era: up to the era's last water year, with a sample from
    # before the change; "partly" when the year also has samples from after it
    early <- !is.null(era) && x$wy[1] <= era$last_wy && any(x$collectDate < era$start)
    thin <- short || below || early
    why <- c(
      if (short) sprintf("%d of %s usual months sampled (needs %d)", months, format(usual), need),
      if (below) sprintf("below detection in %d of %d sampled months", sum(bdl), months),
      if (early) paste0(if (any(x$collectDate >= era$start)) "partly " else "", era$reason),
      annual_signals_notes(site, analyte, x$wy[1], short, skip = era$id))
    data.frame(site = site, year = as.integer(x$wy[1]), signal = signal,
               value = if (is.finite(value)) round(value, ANNUAL_SIGNALS_DIGITS) else NA_real_,
               unit = ANNUAL_SIGNALS_UNITS[[signal]],
               effort = round(as.numeric(months), ANNUAL_SIGNALS_DIGITS),
               effort_unit = ANNUAL_SIGNALS_EFFORT_UNIT, thin = thin,
               note = paste(why, collapse = "; "), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# The attributes the Atlas reads, from the bundle's build record.
annual_signals_attrs <- function(x, built) {
  get1 <- function(v, what) {
    if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(trimws(as.character(v))))
      stop(sprintf("the bundle's build record has no %s; the feed needs it", what), call. = FALSE)
    trimws(as.character(v))
  }
  rel <- neon_release_info(built)
  release <- if (length(rel$releases)) {
    paste0(paste(rel$releases, collapse = ", "),
           if (!is.na(rel$provisional_from)) paste0(", and PROVISIONAL from ", rel$provisional_from) else "")
  } else "PROVISIONAL (no release tags recorded)"
  attr(x, "contract") <- ANNUAL_SIGNALS_CONTRACT
  attr(x, "product") <- get1(built$product, "product")
  attr(x, "release") <- release
  attr(x, "data_through") <- substr(get1(built$data_through, "data_through"), 1L, 10L)
  attr(x, "thin_rule") <- annual_signals_thin_rule()
  attr(x, "signals") <- ANNUAL_SIGNALS_TEXT[sort(unique(x$signal), method = "radix")]
  x
}

# The whole feed from a bundle as saved (data/neon_swc.rds), sorted by site,
# year and signal, with the contract's attributes. No build date or time, so the
# same bundle always gives the same feed.
annual_signals_build <- function(bundle) {
  r <- annual_signals_rows(bundle)
  L <- r$long
  through <- as.Date(substr(as.character(r$built$data_through), 1L, 10L))
  if (is.na(through)) stop("the bundle's build record has no data_through date", call. = FALSE)
  usual <- annual_signals_usual_months(L)
  sites <- sort(unique(as.character(L$site)), method = "radix")
  parts <- list(annual_signals_empty())
  for (s in sites) {
    u <- usual[usual$site == s, , drop = FALSE]
    for (sig in names(ANNUAL_SIGNALS_ANALYTE))
      parts[[length(parts) + 1L]] <- annual_signals_one(L, s, sig, u$need, u$usual, through)
  }
  sig <- do.call(rbind, parts)
  sig <- sig[order(sig$site, sig$year, sig$signal, method = "radix"), names(ANNUAL_SIGNALS_COLS), drop = FALSE]
  rownames(sig) <- NULL
  annual_signals_attrs(sig, r$built)
}

# Every way `x` breaks the contract, as plain sentences; character(0) when it
# meets it. The checks of the suite's contract (Small Mammal's
# annual_signals_contract_problems()) plus the Atlas reader's own: four-letter
# site codes, years 1990 to 2100, text that is valid UTF-8.
annual_signals_contract_problems <- function(x) {
  p <- character(0)
  if (!identical(class(x), "data.frame")) p <- c(p, "not a plain data.frame")
  if (!identical(names(x), names(ANNUAL_SIGNALS_COLS)))
    return(c(p, paste("columns are not", paste(names(ANNUAL_SIGNALS_COLS), collapse = ", "))))
  type <- vapply(x, function(v) class(v)[1], character(1))
  if (any(type != ANNUAL_SIGNALS_COLS))
    p <- c(p, paste("wrong type:", paste(names(x)[type != ANNUAL_SIGNALS_COLS], collapse = ", ")))
  for (k in c("site", "year", "signal", "unit", "effort_unit", "thin", "note"))
    if (anyNA(x[[k]])) p <- c(p, sprintf("NA in %s", k))
  if (!nrow(x)) return(c(p, "no rows"))
  for (k in c("site", "signal", "unit", "effort_unit", "note"))
    if (!all(validUTF8(x[[k]]))) p <- c(p, sprintf("%s holds text that is not valid UTF-8", k))
  if (any(!grepl("^[A-Z]{4}$", x$site))) p <- c(p, "a site is not a four-letter NEON code")
  if (any(x$year < 1990L | x$year > 2100L, na.rm = TRUE)) p <- c(p, "a year outside 1990 to 2100")
  if (anyDuplicated(paste(x$site, x$year, x$signal))) p <- c(p, "more than one row per site, year and signal")
  undef <- is.na(x$value) & !is.nan(x$value)
  if (any(!undef & !is.finite(x$value))) p <- c(p, "value not finite")
  if (any(undef & !(x$thin %in% TRUE & nzchar(x$note) %in% TRUE)))
    p <- c(p, "an undefined value on a row that is not thin or has no note saying why")
  if (!all(is.finite(x$effort) & x$effort >= 0)) p <- c(p, "effort not finite or negative")
  if (isTRUE(any(x$effort == 0, na.rm = TRUE))) p <- c(p, "a row for a water year with no sampled month")
  if (any(x$thin %in% TRUE & !nzchar(x$note))) p <- c(p, "a thin row with no note saying why")
  if (any(tapply(x$unit, x$signal, function(u) length(unique(u))) != 1L))
    p <- c(p, "more than one unit for a signal")
  if (!all(x$signal %in% names(ANNUAL_SIGNALS_UNITS)) ||
      !all(x$unit == ANNUAL_SIGNALS_UNITS[x$signal]))
    p <- c(p, "a signal or unit not in ANNUAL_SIGNALS_UNITS")
  if (!all(x$effort_unit == ANNUAL_SIGNALS_EFFORT_UNIT)) p <- c(p, "an effort unit other than sampled months")
  a <- attributes(x)
  if (!identical(a$contract, ANNUAL_SIGNALS_CONTRACT)) p <- c(p, "contract attribute missing or wrong")
  if (!identical(a$product, ANNUAL_SIGNALS_PRODUCT)) p <- c(p, "product attribute missing or wrong")
  for (k in c("release", "data_through", "thin_rule"))
    if (!is.character(a[[k]]) || length(a[[k]]) != 1L || is.na(a[[k]]) || !nzchar(a[[k]]))
      p <- c(p, sprintf("%s attribute missing", k))
  if (!is.character(a$signals) || is.null(names(a$signals)) ||
      !setequal(names(a$signals), unique(x$signal)) || anyNA(a$signals) || any(!nzchar(a$signals)))
    p <- c(p, "signals attribute must name one sentence per signal")
  extra <- setdiff(names(a), c("names", "row.names", "class", "contract", "product", "release",
                               "data_through", "thin_rule", "signals"))
  if (length(extra)) p <- c(p, paste("unexpected attributes:", paste(extra, collapse = ", ")))
  p
}
