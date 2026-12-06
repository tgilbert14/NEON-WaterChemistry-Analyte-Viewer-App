#!/usr/bin/env Rscript

# Tests for the shared climate layer, version 2026-12-2: R/climate.R, data/driver_priors.csv,
# data/climate.rds, data/climate_aquatic.rds and data/aquatic_settings.csv.
# No network. Runs from anywhere: Rscript --vanilla climate-v2/tests/test_climate.R
#
# The checks that need tests/fixtures/ (the six live apps' frozen 2026-12-1 answers, the
# 2026-12-1 table and Plant Diversity's survey functions) and the byte-level release claims run
# in the staging folder only. Copied into an app as scripts/test_climate.R, the file runs
# everything else with the weather files that app ships (data/climate.rds, data/climate_aquatic.rds
# or both) and says which parts it skipped. Each app's ci/test.sh also calls climate_ci_check()
# with its own kinds, responses and manifest (see SYNC.md in the staging folder).

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(file_arg)) normalizePath(file.path(dirname(file_arg), "..")) else normalizePath(".")
source(file.path(root, "R", "climate.R"))
fixtures <- file.path(root, "tests", "fixtures")
STAGING <- file.exists(file.path(fixtures, "golden_2026-12-1.rds"))
data_dir <- file.path(root, "data")
HAS_TERRESTRIAL <- file.exists(file.path(data_dir, "climate.rds"))
HAS_AQUATIC <- file.exists(file.path(data_dir, "climate_aquatic.rds"))
if (!HAS_TERRESTRIAL && !HAS_AQUATIC) stop("FAIL: this copy has neither data/climate.rds nor data/climate_aquatic.rds", call. = FALSE)
WFILE <- c(terrestrial = "climate.rds", aquatic = "climate_aquatic.rds")
KINDS <- names(WFILE)[c(HAS_TERRESTRIAL, HAS_AQUATIC)]
K1 <- KINDS[1]; K2 <- setdiff(names(WFILE), K1)

passed <- 0L; skipped <- character(0)
check <- function(ok, label) {
  if (!isTRUE(ok)) stop(sprintf("FAIL: %s", label), call. = FALSE)
  passed <<- passed + 1L
  cat(sprintf("PASS %02d: %s\n", passed, label))
}
skip <- function(label) { skipped <<- c(skipped, label); cat(sprintf("SKIP: %s\n", label)) }
errmsg <- function(expr) tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))

# Every card line and link table made below is kept, so the wording and "no r under six" checks
# at the end cover all of them.
ALL_LINES <- character(0); ALL_LINKS <- list()
run <- function(...) {
  t <- climate_driver_test(...)
  if (!is.null(t$links)) ALL_LINKS[[length(ALL_LINKS) + 1L]] <<- t$links
  t
}
card <- function(t, ...) {
  ln <- climate_card_lines(t, ...)
  ALL_LINES <<- c(ALL_LINES, unlist(ln[setdiff(names(ln), "tier")]))
  ln
}

# ---- setting rules ---------------------------------------------------------------------------
nrm <- function(...) {
  base <- list(t_warm = 22, t_cold = -3, months_frozen = 2L, aridity = 1.2, share_jas = 0.30,
               share_oct_mar = 0.45, share_apr_sep = 0.55, precip_oct_may_mm = 500)
  x <- utils::modifyList(base, list(...)); as.data.frame(x)
}
rule <- function(...) .clim_setting_rule(nrm(...))[1]
check(rule() == "temperate_forest" && rule(aridity = 0.7) == "grassland_savanna" &&
        rule(aridity = 0.2, share_jas = 0.5) == "monsoon_desert" &&
        rule(aridity = 0.3, share_jas = 0.2, share_oct_mar = 0.55) == "cold_desert" &&
        rule(aridity = 0.4, share_jas = 0.01, share_oct_mar = 0.85, t_cold = 8) == "mediterranean" &&
        rule(aridity = 2.5, share_jas = 0.06, share_oct_mar = 0.75, t_cold = 3) == "maritime_forest" &&
        rule(t_cold = 10, aridity = 1.0) == "southeast_warm_humid" &&
        rule(months_frozen = 5L, t_warm = 15, t_cold = -6) == "montane_snowfed" &&
        rule(t_warm = 26, t_cold = 23, aridity = 0.5) == "tropical_dry" &&
        rule(t_warm = 17, t_cold = 14, aridity = 3) == "tropical_wet",
      "each terrestrial rule assigns its setting")
check(rule(months_frozen = 8L, t_warm = 5, t_cold = -25, aridity = 0.64, share_oct_mar = 0.3) == "cold_snowbound",
      "a site frozen for most of the year is cold before it is dry")
check(rule(aridity = 0.33, share_jas = 0.33, share_oct_mar = 0.23) == "grassland_savanna",
      "a semi-arid site with neither a summer nor a winter rain season is grassland, not desert")

anrm <- function(...) {
  base <- list(site = "TEST", waterbody = "wadeable stream", t_warm = 22, t_cold = -3, months_frozen = 2L, aridity = 1.2,
               share_jas = 0.30, share_oct_mar = 0.45, snow_ratio = 0.02, wettest3 = "May to Jul")
  as.data.frame(utils::modifyList(base, list(...)), stringsAsFactors = FALSE)
}
arule <- function(...) .clim_aquatic_setting_rule(anrm(...))[1]
check(arule(waterbody = "large river", months_frozen = 9L) == "aq_large_river" &&
        arule(waterbody = "lake", months_frozen = 8L) == "aq_arctic_lake" &&
        arule(waterbody = "lake", months_frozen = 5L, aridity = 0.68) == "aq_prairie_lake" &&
        arule(waterbody = "lake", months_frozen = 5L, aridity = 1.2) == "aq_icecovered_lake" &&
        arule(waterbody = "lake", months_frozen = 0L, aridity = 0.94, t_cold = 13) == "aq_warm_lake" &&
        arule(t_warm = 27, t_cold = 24, aridity = 1.1) == "aq_tropical_stream" &&
        arule(months_frozen = 7L, snow_ratio = 0.3) == "aq_arctic_stream" &&
        arule(snow_ratio = 0.20) == "aq_snowmelt_stream" &&
        arule(aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68, share_jas = 0.25) == "aq_desert_stream" &&
        arule(aridity = 0.38, t_cold = -1.3, share_oct_mar = 0.21) == "aq_dryland_stream" &&
        arule(aridity = 2.4, share_oct_mar = 0.75, share_jas = 0.05) == "aq_maritime_stream" &&
        arule(aridity = 0.7, share_oct_mar = 0.84, share_jas = 0.01) == "aq_winter_wet_stream" &&
        arule(aridity = 0.81, share_oct_mar = 0.60) == "aq_mountain_dry_stream" &&
        arule(aridity = 0.81, share_oct_mar = 0.26) == "aq_plains_stream" &&
        arule(aridity = 1.09, t_cold = 7.2) == "aq_southeast_stream" &&
        arule(aridity = 1.4, t_cold = 2.5) == "aq_humid_stream",
      "each aquatic rule assigns its setting, waterbody type first")
check(arule(aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68, share_jas = 0.25, snow_ratio = 0) == "aq_desert_stream" &&
        arule(aridity = 0.21, t_cold = 3, share_oct_mar = 0.68, share_jas = 0.25) == "aq_dryland_stream" &&
        arule(waterbody = "lake", aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68) == "aq_prairie_lake" &&
        !any(vapply(c(CLIMATE_AQUATIC_SITES, CLIMATE_TERRESTRIAL_SITES), grepl, logical(1),
                    x = paste(deparse(.clim_aquatic_setting_rule), collapse = " "), fixed = TRUE)),
      "a warm winter-wet desert stream is reached by the numbers alone; the rules name no site")
check(grepl("Unknown waterbody type", errmsg(arule(waterbody = "pond"))), "an unknown waterbody type stops the build")

# ---- pre-season window ---------------------------------------------------------------------
check(identical(.clim_preseason_months(c(-6, -4, 0, 6, 12, 17, 20, 19, 15, 9, 3, -3)), 2:4) &&
        identical(.clim_preseason_months(c(8, 10, 13, 17, 21, 26, 28, 27, 24, 18, 12, 8)), c(12L, 1L, 2L)) &&
        identical(.clim_preseason_months(c(-25, -26, -24, -17, -6, 2, 4.9, 4, 0, -9, -18, -23)), 5:7),
      "the pre-season window ends in the first month at 5 °C, is December to February where no month is colder, and ends in the warmest month where none reaches it")

# ---- daily to monthly, snow, onset -------------------------------------------------------------
dy <- data.frame(year = 2001L, yday = 1:365, prcp = 1, tmax = c(rep(-2, 31), rep(20, 334)), tmin = c(rep(-10, 31), rep(8, 334)))
mm <- climate_monthly_from_daily(dy, "TEST", 40)
check(nrow(mm) == 12L && mm$precip_mm[1] == 31 && mm$precip_mm[2] == 28 && mm$pet_mm[1] == 0 && mm$pet_mm[7] > 100 &&
        isTRUE(all.equal(mm$wb_mm, round(mm$precip_mm - mm$pet_mm, 1))),
      "daily values sum to complete months, and no evaporative demand is counted on frozen days")
check(nrow(climate_monthly_from_daily(dy[-200, ], "TEST", 40)) == 11L, "a month with a missing day is left out")
swe <- rep(0, 730); swe[320:480] <- 40; swe[481:485] <- 0; swe[486:488] <- 5
w <- data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe)
sn <- climate_snow_from_daily(w, "TEST")
check(nrow(sn) == 1L && sn$year == 2002L && sn$melt_doy == 481L - 365L && sn$snow_days == 164L && sn$swe_max_mm == 40,
      "the snow-free date is the day after the longest run of snow cover, not after a late flurry")
swe3 <- rep(0, 730); swe3[300:730] <- 60
check(is.na(climate_snow_from_daily(data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe3), "TEST")$melt_doy),
      "a pack that outlasts September has no snow-free date")
rain <- rep(0, 365); rain[c(150, 190, 195)] <- c(50, 8, 15)
on <- climate_onset_from_daily(data.frame(year = 2001L, yday = 1:365, prcp = rain), "TEST", threshold_mm = 20)
check(on$monsoon_onset_doy == 195L, "monsoon onset counts rain from 15 June only and is the day the total reaches the threshold")

# ---- seasonal windows, calendar and water year ---------------------------------------------------
mon <- expand.grid(month = 1:12, year = 2001:2003); mon$site <- "TEST"
mon$precip_mm <- mon$month + 100 * (mon$year - 2001); mon$temp_c <- mon$month; mon$wb_mm <- 0; mon$pet_mm <- 0
st <- data.frame(site = "TEST", preseason_months = "12,1,2", preseason_label = "December to February", stringsAsFactors = FALSE)
se <- climate_seasonal(mon, settings = st)
check(is.na(se$precip_winter[se$year == 2001]) &&
        se$precip_winter[se$year == 2002] == sum(10:12) + sum(1:3 + 100) &&
        se$precip_monsoon[se$year == 2002] == sum(7:9 + 100) && max(se$year) == 2003L,
      "a winter is credited to the year it ends, a window missing a month is NA, and no year past the record appears")
check(se$precip_wy[se$year == 2002] == sum(10:12) + sum(1:9 + 100) &&
        se$precip_cool[se$year == 2002] == sum(10:12) + sum(1:5 + 100) &&
        se$precip_gs[se$year == 2002] == sum(4:9 + 100),
      "water year 2002 is October 2001 to September 2002; its winter, cool season and growing season lie inside it")
check(!.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_winter) && !.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_wy) &&
        .clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_wet_trop) && !.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$temp_winter),
      "a window crosses the water-year boundary only when September runs on into October inside it")
check(identical(.clim_year_basis("swc_spc"), "water_year") && identical(.clim_year_basis("swc_doc"), "water_year") &&
        identical(.clim_year_basis("inv_density"), "calendar") && identical(.clim_year_basis("mammal_cpue"), "calendar"),
      "conductance and DOC are water-year responses; every other response stays a calendar year")

# ---- pairs and tiers -------------------------------------------------------------------------
x <- data.frame(year = 2010:2020, x = 1:11); y <- data.frame(year = c(2011:2014, 2016:2020), value = 1:9)
pr <- climate_pairs(x, y, 1L)
check(nrow(pr) == 9L && !2014 %in% pr$year && all(pr$response_year - pr$year == 1L),
      "a lag pairs years, and a missing response year drops its pair")
tier <- function(...) climate_evidence_tier(...)
check(tier("lead", 5, 0.9, NA, NA, NA, NA, NA, "+") == "too_few" &&
        tier("lead", 8, 0.3, 0.4, 0.6, -0.5, 0.8, 0.3, "+") == "no_clear_link" &&
        tier("lead", 8, 0.75, 0.03, 0.2, 0.1, 0.95, 0.7, "+") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+") == "supported" &&
        tier("lead", 12, 0.8, 0.03, 0.2, 0.4, 0.94, 0.7, "+") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, -0.1, "+") == "suggestive" &&
        tier("lead", 12, -0.8, 0.004, 0.02, -0.94, -0.4, -0.7, "+") == "opposite" &&
        tier("second", 12, 0.8, 0.004, 0.2, 0.4, 0.94, 0.7, "+") == "no_clear_link" &&
        tier("explore", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "") == "suggestive",
      "tiers: under 6 pairs says nothing, a lead needs p < 0.05, supported needs 10 pairs, p < 0.01 and the detrended direction, other drivers use the corrected p and stop at suggestive")
check(tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+", confidence = "low") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+", confidence = "moderate") == "supported" &&
        tier("lead", 12, -0.8, 0.004, 0.02, -0.94, -0.4, -0.7, "+", confidence = "low") == "opposite",
      "a lead stated with low confidence stops at suggestive (decision 5); other tiers are untouched")

# ---- the driver table ---------------------------------------------------------------------------
pri_path <- file.path(data_dir, "driver_priors.csv")
P <- climate_read_priors(pri_path)
check(nrow(P) == 164L && identical(unique(P$version), "2026-12-2") && identical(names(P), CLIMATE_PRIOR_COLS),
      "data/driver_priors.csv is version 2026-12-2 with 164 rows and passes its checks")
counts <- table(P$response)
check(all(counts[c("mammal_cpue", "greenup_doy", "plant_richness_m2", "plant_intro_pct", "beetle_activity", "mosq_activity", "bird_index")] ==
            c(14, 14, 12, 11, 11, 11, 11)) && counts[["veg_dbh_increment"]] == 11L &&
        sum(counts[c("swc_spc", "swc_doc")]) == 36L && sum(counts[c("inv_density", "inv_ept_share")]) == 33L,
      "84 rows carried from 2026-12-1, 11 for Vegetation, 36 for Water Chemistry, 33 for Inverts")
veg_rows <- P[P$response == "veg_dbh_increment", ]
check(all(P$testable[P$response == "veg_dbh_increment"] == "no") && all(P$testable[P$response != "veg_dbh_increment"] == "yes") &&
        sum(veg_rows$tier == "lead") == 2L && all(veg_rows$confidence[veg_rows$tier == "lead"] == "low") && sum(veg_rows$tier == "none") == 9L,
      "Vegetation is marked not testable in the table's `testable` column: two low-confidence leads and nine none")
if (STAGING) {
  old <- utils::read.csv(file.path(fixtures, "driver_priors_2026-12-1.csv"), stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  for (col in setdiff(names(old), "lag_years")) old[[col]][is.na(old[[col]])] <- ""
  carried <- P[seq_len(84), setdiff(names(old), "version")]
  rownames(carried) <- NULL
  check(nrow(old) == 84L && isTRUE(all.equal(carried, old[, setdiff(names(old), "version")], check.attributes = FALSE)) &&
          all(P$testable[1:84] == "yes"),
        "the 84 rows of 2026-12-1 are unchanged in every column but the version (the brief counts 83)")
} else skip("the 2026-12-1 rows unchanged (needs tests/fixtures)")
text_cols <- unlist(P[, c("reason", "waiting_for", "source_label")])
check(!any(grepl("\\b(drives|causes|explains)\\b", text_cols, ignore.case = TRUE)) && !any(grepl("\u2014", text_cols)) &&
        !any(grepl("\\bEPT\\b|\\bet al\\b", text_cols)) && all(grepl("^https://", P$source_url[nzchar(P$source_url)])),
      "the table never says drives, causes or explains, has no em dash, spells out EPT and links every source")
aq_dom <- .clim_setting_domain(P$setting) == "aquatic"
check(all(P$response[aq_dom] %in% c("swc_spc", "swc_doc", "inv_density", "inv_ept_share")) &&
        setequal(unique(P$setting[aq_dom]), names(CLIMATE_AQUATIC_SETTING_LABELS)) &&
        all(P$site[aq_dom & nzchar(P$site)] %in% CLIMATE_AQUATIC_SITES),
      "aquatic rows use the 16 aquatic settings, aquatic responses and aquatic site codes only")
after23 <- grepl("written after the author had seen the 2023 high-water records, so not a clean pre-registration", P$basis, fixed = TRUE)
check(setequal(paste(P$setting[after23], P$response[after23], P$tier[after23], P$confidence[after23]),
               c("aq_snowmelt_stream inv_density lead low", "aq_winter_wet_stream inv_density lead low")) && sum(after23) == 2L,
      "the two Inverts density leads written after the 2023 high-water records say so in their basis (lead decision 8)")
# A broken copy of the table is refused, each for its own reason.
broken <- function(edit) {
  q <- utils::read.csv(pri_path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  q <- edit(q); f <- tempfile(fileext = ".csv")
  utils::write.csv(q, f, row.names = FALSE, na = "")
  errmsg(climate_read_priors(f))
}
i_spc <- function(q) which(q$setting == "aq_humid_stream" & q$response == "swc_spc" & q$tier == "lead")
check(nzchar(broken(function(q) { q$driver[i_spc(q)] <- "precip_wet_trop"; q })) &&
        nzchar(broken(function(q) { q$driver[i_spc(q)] <- "temp_preseason"; q })),
      "a water-year response may not name a window that runs across two water years")
check(nzchar(broken(function(q) q[-which(q$setting == "aq_warm_lake" & q$response == "inv_density"), ])) &&
        nzchar(broken(function(q) { q$version <- "2026-12-1"; q })) &&
        nzchar(broken(function(q) { q$testable[q$response == "veg_dbh_increment"][1] <- "yes"; q })) &&
        nzchar(broken(function(q) { q$site[q$site == "CRAM"] <- "SRER"; q })) &&
        nzchar(broken(function(q) { q$setting[q$site == "CRAM"] <- "aq_humid_stream"; q })) &&
        nzchar(broken(function(q) { q$setting[q$setting == "aq_large_river" & q$response == "swc_spc"] <- "temperate_forest"; q })),
      "a missing cell, a wrong version, a mixed testable flag, a site of the wrong kind, a site lead over a stated setting lead, and a cross-domain row are each refused")
bad_dir <- file.path(tempdir(), "badtable"); dir.create(bad_dir, showWarnings = FALSE)
invisible(file.copy(file.path(data_dir, WFILE[[K1]]), bad_dir, overwrite = TRUE))
writeLines(readLines(pri_path)[-2], file.path(bad_dir, "driver_priors.csv"))     # drops a lead row
warned <- FALSE
bad <- withCallingHandlers(climate_load(file.path(bad_dir, WFILE[[K1]])),
                           warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") })
check(is.null(bad) && warned, "a bundle beside a table that fails its checks does not load, and says why")
pri <- function(bb, s, r, m = NA_integer_) climate_priors_for(bb, s, r, survey_month = m)

if (HAS_TERRESTRIAL) {
  # ---- the committed terrestrial bundle ----------------------------------------------------------
  raw <- readRDS(file.path(data_dir, "climate.rds"))
  check(raw$meta$years[1] == 1991L && raw$meta$years[2] >= 2025L && identical(raw$meta$schema, CLIMATE_SCHEMA),
        "data/climate.rds is the suite climate schema, 1991 to 2025 or later")
  b <- climate_load(file.path(data_dir, "climate.rds"))
  check(isTRUE(climate_validate(raw, 47L)) && isTRUE(climate_validate(b, 47L)) && nrow(b$settings) == 47L &&
          setequal(b$settings$site, CLIMATE_TERRESTRIAL_SITES),
        "the terrestrial file loads, holds the 47 terrestrial sites and passes climate_validate(b, 47) as before")
  check(identical(b$meta$priors_version, "2026-12-2") && identical(b$meta$priors_version_built, "2026-12-1") &&
          identical(b$meta$priors_md5, unname(tools::md5sum(pri_path))) && nrow(b$priors) == 95L &&
          all(.clim_setting_domain(b$priors$setting) == "terrestrial"),
        "loading reads the terrestrial rows of the 2026-12-2 table beside the file and records both versions")
  again <- climate_settings(b$normals, b$climatology)
  check(identical(again$setting, b$settings$setting) && identical(again$preseason_months, b$settings$preseason_months),
        "every terrestrial site's setting is what the rules give for its normals")
  set_of <- function(bb, s) bb$settings$setting[bb$settings$site == s]
  check(set_of(b, "SRER") == "monsoon_desert" && set_of(b, "JORN") == "monsoon_desert" && set_of(b, "MOAB") == "cold_desert" &&
          set_of(b, "BARR") == "cold_snowbound" && set_of(b, "HARV") == "temperate_forest" && set_of(b, "CPER") == "grassland_savanna" &&
          set_of(b, "SJER") == "mediterranean" && set_of(b, "PUUM") == "tropical_wet",
        "Santa Rita and Jornada are monsoon deserts; Utqiagvik is cold, not dry")
  k20 <- climate_rank(b, "SRER", "precip_monsoon", 2020L); k21 <- climate_rank(b, "SRER", "precip_monsoon", 2021L)
  check(k20$rank == 1L && k21$rank == k21$n && k20$n >= 35L && grepl("the driest of", climate_rank_words(b, "SRER", "precip_monsoon", 2020L)),
        "at Santa Rita the 2020 monsoon is the driest on record and 2021 the wettest")
  y_any <- data.frame(year = 2014:2025, value = as.numeric(1:12))
  e1 <- errmsg(climate_setting(b, "SYCA")); e3 <- errmsg(climate_driver_test(b, "SYCA", "mammal_cpue", y_any))
  e4 <- errmsg(climate_driver_test(b, "SRER", "swc_spc", y_any))
  check(grepl("^SYCA is an aquatic site\\. Its weather is in data/climate_aquatic\\.rds", e1) && identical(e3, e1) &&
          identical(e4, "swc_spc is measured at aquatic sites; load data/climate_aquatic.rds for it.") && is.null(climate_setting(b, "ZZZZ")),
        "the terrestrial file refuses an aquatic code and an aquatic response, naming the file to load")

  # ---- the test and the card, terrestrial ------------------------------------------------------
  mons <- climate_driver_series(b, "SRER", "precip_monsoon")
  resp <- data.frame(year = mons$year + 1L, value = mons$x / 50 + rep(c(-1, 1), length.out = nrow(mons)))
  resp <- resp[resp$year %in% 2014:2025, ]
  t1 <- run(b, "SRER", "mammal_cpue", resp, explore = c(precip_gs = 1L, precip_winter = 0L, temp_preseason = 0L), nperm = 500L)
  L <- t1$links
  check(L$role[1] == "lead" && L$driver[1] == "precip_monsoon" && L$lag[1] == 1L && L$r[1] > 0.8 && L$n[1] == nrow(resp) &&
          !"precip_gs" %in% L$driver && all(L$p > 0, na.rm = TRUE) && all(L$p_adj >= L$p - 1e-9, na.rm = TRUE),
        "the stated lead is tested at its lag, a window that repeats it is not counted again, and no p is zero")
  c1 <- card(t1, "Catch rate", "small mammals")
  check(grepl("^Monsoon desert: ", c1$setting) && grepl("Expected main driver: July to September rain, the year before", c1$driver) &&
          grepl("the year after a wetter July to September", c1$driver),
        "the card names the setting, the stated driver and the result in plain words")
  c2 <- card(run(b, "HARV", "mammal_cpue", resp, nperm = 200L), "Catch rate", "small mammals")
  check(c2$tier == "none" && grepl("^No weather driver is stated for small mammals here", c2$driver) && grepl("^Waiting for ", c2$caveat),
        "where no weather driver is stated the card says so and says what it waits for")
  t3 <- run(b, "SRER", "mammal_cpue", resp[1:4, ], nperm = 200L)
  c3 <- card(t3, "Catch rate", "small mammals")
  check(c3$tier == "too_few" && identical(c3$caveat, "4 of 6 year-pairs so far.") && !grepl("r = ", paste(c3$driver, c3$caveat)) &&
          is.na(t3$links$r[1]),
        "under six pairs a lagged driver's card reads \"4 of 6 year-pairs so far\" and no r leaves the test")
  c0 <- card(run(b, "SRER", "mammal_cpue", data.frame(year = integer(), value = numeric()), nperm = 200L), "Catch rate", "small mammals")
  check(c0$tier == "too_few" && identical(c0$caveat, "0 usable year-pairs so far."),
        "a site with no usable pairs for a lagged driver reads \"0 usable year-pairs so far\"")
  strong <- data.frame(year = 2014:2025, value = b$seasonal$precip_monsoon[b$seasonal$site == "SRER" & b$seasonal$year %in% 2013:2024] +
                         rep(c(-5, 5), 6))
  t6 <- run(b, "SRER", "mammal_cpue", strong, nperm = 2000L)
  c6 <- card(t6, "Catch rate", "small mammals")
  check(c6$tier == "supported" && grepl("p under 0.001", c6$caveat) && !grepl("p = under", c6$caveat) && isFALSE(t6$links$capped[1]),
        "a moderate-confidence lead can still read supported, and a very small p reads \"p under 0.001\"")
  blow <- b; blow$priors$confidence[blow$priors$setting == "monsoon_desert" & blow$priors$response == "mammal_cpue" & blow$priors$tier == "lead"] <- "low"
  t7 <- run(blow, "SRER", "mammal_cpue", strong, nperm = 2000L)
  c7 <- card(t7, "Catch rate", "small mammals")
  check(c7$tier == "suggestive" && isTRUE(t7$links$capped[1]) && identical(t7$links$confidence[1], "low") &&
          grepl("^Suggestive, not settled, because the expectation was stated with low confidence: p under 0.001 for this one stated test", c7$caveat),
        "the same result under a low-confidence lead reads suggestive and says why")
  one <- run(b, "SRER", "mammal_cpue", strong, nperm = 2000L)
  one$links <- one$links[1, ]; one$tried <- 1L; one$links$tier <- "suggestive"; one$links$p <- 0.019
  c8 <- card(one, "Catch rate", "small mammals")
  check(identical(c8$caveat, "Suggestive, not settled: p = 0.019 for this one stated test."),
        "with one driver tried the caveat reads \"Suggestive, not settled: p = 0.019 for this one stated test.\"")
  bs <- b
  i <- which(bs$priors$setting == "temperate_forest" & bs$priors$response == "mammal_cpue" & bs$priors$tier == "none")
  bs$priors$tier[i] <- "lead"; bs$priors$driver[i] <- "seed_fall"; bs$priors$sign[i] <- "+"
  bs$priors$lag_years[i] <- 1L; bs$priors$confidence[i] <- "moderate"
  seed <- data.frame(year = 2015:2024, x = c(4, 40, 6, 9, 55, 5, 30, 7, 61, 8))
  mice <- data.frame(year = 2016:2025, value = c(2.1, 4.3, 2.0, 2.8, 4.9, 2.6, 3.2, 2.2, 5.4, 2.5))
  t4 <- run(bs, "HARV", "mammal_cpue", mice, nperm = 500L, signals = list(seed_fall = seed))
  c4 <- card(t4, "Catch rate", "mice and chipmunks")
  check(length(i) == 1L && t4$links$driver[1] == "seed_fall" && t4$links$n[1] == 10L && t4$links$r[1] > 0.8 &&
          grepl("Expected main driver: seed fall, the year before", c4$driver) && grepl("the year after a larger seed crop", c4$driver),
        "a yearly signal from another product can be the stated driver, tested the same way")
  c5 <- card(run(bs, "HARV", "mammal_cpue", mice, nperm = 200L), "Catch rate", "mice and chipmunks")
  check(c5$tier == "too_few" && identical(c5$caveat, "Seed fall is not measured at this site."),
        "a stated signal with no series at the site says it is not measured there")

  # ---- six live apps: unchanged except where decision 5 caps a tier ----------------------------------
  if (STAGING) {
    fx <- readRDS(file.path(fixtures, "six_app_feeds.rds"))
    gold <- readRDS(file.path(fixtures, "golden_2026-12-1.rds"))
    explore_of <- function(s) {
      kv <- strsplit(strsplit(s, ",")[[1]], "=")
      stats::setNames(as.integer(vapply(kv, `[`, "", 2)), vapply(kv, `[`, "", 1))
    }
    # 2026-12-1 wording to 2026-12-2 wording, for the lines decision 8 rewords. Nothing else may change.
    reword <- function(x) {
      if (is.null(x)) return(x)
      x <- sub("^Suggestive, not settled\\. P = ([0-9.]+)\\.$", "Suggestive, not settled: p = \\1 for this one stated test.", x)
      x <- sub("^Suggestive, not settled\\. P under 0\\.001\\.$", "Suggestive, not settled: p under 0.001 for this one stated test.", x)
      x <- sub("^Suggestive, not settled\\. ", "Suggestive, not settled: ", x)
      x <- sub("^([1-5]) usable (years|year-pairs) so far\\. Six are needed before a direction is stated\\.$", "\\1 of 6 \\2 so far.", x)
      sub("^0 usable (years|year-pairs) so far\\. Six are needed before a direction is stated\\.$", "0 usable \\1 so far.", x)
    }
    numeric_cols <- c("role", "driver", "label", "more", "lag", "expected", "n", "p", "p_adj", "lo", "hi", "r_detrended",
                      "measured", "first_year", "last_year", "years")
    tier_moves <- character(0); r_blanked <- 0L; bad <- character(0); reworded <- 0L
    for (g in gold$results) {
      a <- fx$apps[fx$apps$app == g$app & fx$apps$response == g$response, ]
      y <- fx$feeds[fx$feeds$app == g$app & fx$feeds$response == g$response & fx$feeds$site == g$site, c("year", "value")]
      t <- run(b, g$site, g$response, y, explore = explore_of(a$explore))
      ln <- card(t, a$noun, a$plural, up = a$up, down = a$down)
      id <- paste(g$app, g$site, g$response)
      if (!identical(is.null(g$links), is.null(t$links)) || !identical(g$tried, t$tried) || !identical(g$none, !is.null(t$none))) {
        bad <- c(bad, id); next
      }
      moved <- FALSE
      if (!is.null(g$links)) {
        if (nrow(g$links) != nrow(t$links) || !isTRUE(all.equal(g$links[numeric_cols], t$links[numeric_cols], check.attributes = FALSE))) {
          bad <- c(bad, paste(id, "links")); next
        }
        small <- g$links$n < 6
        r_blanked <- r_blanked + sum(small & is.finite(g$links$r))
        if (!isTRUE(all.equal(g$links$r[!small], t$links$r[!small])) || any(is.finite(t$links$r[small]))) bad <- c(bad, paste(id, "r"))
        for (k in which(g$links$tier != t$links$tier)) {
          ok <- g$links$tier[k] == "supported" && t$links$tier[k] == "suggestive" && isTRUE(t$links$capped[k]) &&
            t$links$confidence[k] == "low"
          if (!ok) bad <- c(bad, paste(id, "tier")) else { moved <- TRUE
            tier_moves <- c(tier_moves, sprintf("%s %s %s lead %s: supported to suggestive", g$app, g$site, g$response, t$links$driver[k])) }
        }
      }
      for (f in union(names(g$lines), names(ln))) {
        want <- if (f == "tier") g$lines$tier else reword(g$lines[[f]])
        if (moved && f == "tier") want <- "suggestive"
        if (moved && f == "caveat") {
          if (!grepl("^Suggestive, not settled, because the expectation was stated with low confidence: p ", ln$caveat)) bad <- c(bad, paste(id, f))
          next
        }
        if (!identical(want, ln[[f]])) bad <- c(bad, paste(id, f))
        if (f != "tier" && !identical(g$lines[[f]], ln[[f]])) reworded <- reworded + 1L
      }
    }
    if (length(bad)) cat("  differences:", paste(utils::head(bad, 20), collapse = "; "), "\n")
    check(!length(bad) && length(gold$results) == 325L,
          sprintf("six live apps, %d site-responses: every n, p, interval, year and line matches 2026-12-1 apart from decision 8's rewording (%d lines) and the r no longer returned under six pairs (%d links)",
                  length(gold$results), reworded, r_blanked))
    cat(sprintf("  decision 5 moves: %s\n", paste(tier_moves, collapse = "; ")))
    check(setequal(tier_moves, c("small-mammal STER mammal_cpue lead precip_gs: supported to suggestive",
                                 "mosquito CPER mosq_activity lead precip_gs: supported to suggestive")),
          "decision 5 changes exactly two live cards: Small Mammal at STER and Mosquito at CPER")
  } else skip("the six live apps against their 2026-12-1 answers (needs tests/fixtures)")

  # ---- the survey month ---------------------------------------------------------------------------
  srer8 <- pri(b, "SRER", "plant_richness_m2", 8L); jorn4 <- pri(b, "JORN", "plant_richness_m2", 4L)
  intro8 <- pri(b, "SRER", "plant_intro_pct", 8L); intro4 <- pri(b, "SRER", "plant_intro_pct", 4L)
  check(identical(srer8$driver, "precip_monsoon") && identical(srer8$tier, "lead") &&
          identical(jorn4$driver, "precip_winter") && identical(jorn4$tier, "lead"),
        "Plant Diversity: SRER surveyed in August follows July to September rain; JORN surveyed in April follows October to March rain")
  check(identical(intro8$tier, "none") && identical(intro8$driver, "") &&
          identical(intro8$reason, "The stated link is winter rain, seen in a spring survey. NEON's yearly survey here is usually in August, during the summer monsoon") &&
          identical(intro4$driver, "precip_winter") && identical(intro4$tier, "lead"),
        "Plant Diversity: introduced share at a late-summer survey states no driver, and keeps winter rain at a spring survey")
  check(identical(attr(srer8, "survey")$note,
                  "NEON's yearly survey here is usually in August, so this card uses the summer monsoon rain of the same year. Rain after the survey is in that total.") &&
          identical(attr(jorn4, "survey")$note, "NEON's yearly survey here is usually in April, so this card uses the winter rain before it.") &&
          is.null(attr(intro8, "survey")$note) && is.null(attr(intro4, "survey")$note),
        "the survey note is Plant Diversity's text, on the richness card only")
  check(identical(pri(b, "SRER", "plant_richness_m2")$driver, c("precip_winter", "precip_monsoon")) &&
          is.null(attr(pri(b, "SRER", "plant_richness_m2"), "survey")) &&
          identical(pri(b, "KONZ", "plant_richness_m2", 8L)$driver, pri(b, "KONZ", "plant_richness_m2")$driver),
        "with no survey month, or outside a two-season setting, the stated rows are left as they are")
  yr <- data.frame(year = 2014:2025, value = b$seasonal$precip_monsoon[b$seasonal$site == "SRER" & b$seasonal$year %in% 2014:2025])
  tl <- run(b, "SRER", "plant_richness_m2", yr, explore = c(precip_gs = 0L), nperm = 300L, survey_month = 8L)
  cl <- card(tl, "Species per quadrat", "plant species")
  check(identical(tl$links$driver[tl$links$role == "lead"], "precip_monsoon") &&
          !"precip_winter" %in% tl$links$driver[tl$links$role != "explore"] && identical(cl$note, attr(srer8, "survey")$note),
        "the August card at SRER leads with monsoon rain alone and carries the survey note")
  t03 <- run(b, "SRER", "plant_richness_m2", yr[1:3, ], nperm = 200L, survey_month = 8L)
  c03 <- card(t03, "Species per quadrat", "plant species")
  z03 <- card(run(b, "SRER", "plant_richness_m2", yr[0, ], nperm = 200L, survey_month = 8L), "Species per quadrat", "plant species")
  check(isTRUE(all(t03$links$lag[t03$links$role == "lead"] == 0L)) && identical(c03$caveat, "3 of 6 years so far.") &&
          identical(z03$caveat, "0 usable years so far.") && identical(c3$caveat, "4 of 6 year-pairs so far."),
        "a same-year driver counts years and a lagged one counts year-pairs; the two words stay apart (lead decision 4)")
  ci <- card(run(b, "SRER", "plant_intro_pct", yr, explore = c(precip_gs = 0L), nperm = 300L, survey_month = 8L),
             "Introduced share of cover", "introduced plants")
  check(ci$tier == "none" && grepl("^No weather driver is stated for introduced plants here\\. The stated link is winter rain", ci$driver),
        "the August introduced-share card states no driver")
  if (STAGING) {
    pd <- new.env(); old_env <- new.env()
    sys.source(file.path(fixtures, "climate_2026-12-1.R"), envir = old_env)
    for (fn in c("climate_setting", "climate_priors_for")) assign(fn, get(fn, envir = old_env), envir = pd)
    sys.source(file.path(fixtures, "pd_survey_9fa6709.R"), envir = pd)
    bold <- old_env$climate_load(file.path(data_dir, "climate.rds"))
    same_choice <- same_note <- logical(0)
    for (s in c("SRER", "JORN")) for (r in c("plant_richness_m2", "plant_intro_pct")) for (m in 1:12) {
      a <- pd$climate_priors_for(pd$clim_for_survey(bold, s, r, m), s, r)
      n <- pri(b, s, r, m)
      key <- sprintf("%s %s %d", s, r, m)
      same_choice[key] <- identical(a$tier, n$tier) && identical(a$driver, n$driver)
      same_note[key] <- identical(pd$clim_survey_note("monsoon_desert", r, m), attr(n, "survey")$note)
    }
    months_of <- function(v) as.integer(sub(".* ", "", names(v)))
    check(all(same_choice[months_of(same_choice) %in% 1:10]) && !any(same_choice[months_of(same_choice) %in% 11:12]),
          "the shared rule picks Plant Diversity's row in every month 1 to 10; in November and December it follows the monsoon that just ended, where the app took winter (no site surveys then)")
    check(all(same_note[months_of(same_note) %in% 4:9]) &&
            !any(same_note[grepl("richness", names(same_note)) & months_of(same_note) %in% c(1:3, 10:12)]),
          "the note matches Plant Diversity's text for surveys in April to September; in January to March and October it says whether the season was still under way")
  } else skip("the survey rule against Plant Diversity's own functions (needs tests/fixtures)")

  # ---- vegetation: stated, never tested ------------------------------------------------------------
  veg_y <- data.frame(year = 2008:2025, value = seq(0.1, 0.9, length.out = 18))
  veg_cards <- lapply(CLIMATE_TERRESTRIAL_SITES, function(s) {
    t <- run(b, s, "veg_dbh_increment", veg_y, explore = c(precip_gs = 0L, temp_spring = 0L), nperm = 200L)
    list(t = t, c = card(t, "Tree growth", "trees"))
  })
  vl <- do.call(rbind, lapply(veg_cards, function(v) v$t$links))
  check(nrow(vl) > 0L && all(is.na(vl$r)) && all(is.na(vl$p)) && all(vl$tier == "not_tested") && all(vl$role == "lead") &&
          all(vapply(veg_cards, function(v) v$t$tried == 0L && isFALSE(v$t$testable), logical(1))) &&
          !any(grepl("r = |p = |p under", unlist(lapply(veg_cards, function(v) unlist(v$c))))),
        "the vegetation response never returns an r or a p, at any of the 47 sites, even for a perfectly smooth series")
  harv_veg <- veg_cards[[which(CLIMATE_TERRESTRIAL_SITES == "HARV")]]$c
  srer_veg <- veg_cards[[which(CLIMATE_TERRESTRIAL_SITES == "SRER")]]$c
  check(harv_veg$tier == "not_tested" && grepl("^Expected main driver: April to September rain minus evaporative demand\\.$", harv_veg$driver) &&
          identical(harv_veg$caveat, "Not tested in this release: 18 years on file.") &&
          srer_veg$tier == "none" && grepl("remeasured every 3 to 5 years", srer_veg$driver) &&
          identical(srer_veg$caveat, "Waiting for a yearly measure of woody growth, which this product does not take here."),
        "HARV states its expectation and says it is not tested; SRER says why there is no yearly number")
} else skip("the terrestrial file, its cards, the six live apps, the survey month and Vegetation (data/climate.rds not in this copy)")

# ---- the aquatic bundle ------------------------------------------------------------------------
if (HAS_AQUATIC) {
  aq <- climate_load(file.path(data_dir, "climate_aquatic.rds"))
  check(!is.null(aq) && isTRUE(climate_validate_aquatic(aq, 34L)) && setequal(aq$settings$site, CLIMATE_AQUATIC_SITES) &&
          identical(aq$meta$domain, "aquatic") && aq$meta$years[1] == 1991L && aq$meta$years[2] >= 2025L &&
          (!STAGING || identical(aq$meta$years, c(1991L, 2025L))) && identical(aq$meta$settings_rules, "2026-12-2") &&
          nrow(aq$priors) == 69L && all(.clim_setting_domain(aq$priors$setting) == "aquatic"),
        "data/climate_aquatic.rds loads, holds the 34 aquatic sites from 1991, built with the 2026-12-2 setting rules, with the 69 aquatic rows of the table")
  check(length(intersect(CLIMATE_AQUATIC_SITES, CLIMATE_TERRESTRIAL_SITES)) == 0L, "no aquatic site code is a terrestrial code")
  aqs <- utils::read.csv(file.path(data_dir, "aquatic_settings.csv"), stringsAsFactors = FALSE)
  m <- merge(aq$pixel, aqs[, c("site", "lat", "lng", "setting", "waterbody")], by = "site", suffixes = c("", ".csv"))
  check(nrow(m) == 34L && isTRUE(all.equal(m$lat, m$lat.csv)) && isTRUE(all.equal(m$lng, m$lng.csv)) &&
          identical(m$setting, aq$settings$setting[match(m$site, aq$settings$site)]),
        "each aquatic site was pulled at the coordinates in data/aquatic_settings.csv, and the table matches the bundle")
  if (HAS_TERRESTRIAL) {
    near <- vapply(seq_len(nrow(m)), function(i) any(abs(raw$pixel$lat - m$lat[i]) < 1e-6 & abs(raw$pixel$lng - m$lng[i]) < 1e-6), logical(1))
    check(!any(near) && !any(aq$pixel$site %in% raw$pixel$site),
          "no aquatic site was pulled at a terrestrial site's coordinates, and neither file holds the other's sites")
  } else skip("aquatic coordinates against the terrestrial file (data/climate.rds not in this copy)")
  caveat_sites <- aqs$site[!is.na(aqs$pixel_caveat) & nzchar(aqs$pixel_caveat)]
  check(setequal(caveat_sites, c("REDB", "TECR", "MCRA", "COMO")) && all(aqs$pixel_caveat[aqs$site %in% caveat_sites] == CLIMATE_AQUATIC_PIXEL_CAVEAT) &&
          identical(CLIMATE_AQUATIC_PIXEL_CAVEAT, "Weather is read at the sampling point; the snow that feeds this stream falls higher in the catchment.") &&
          setequal(aq$settings$site[!is.na(aq$settings$pixel_caveat)], caveat_sites) &&
          all(aq$settings$pixel_caveat[!is.na(aq$settings$pixel_caveat)] == CLIMATE_AQUATIC_PIXEL_CAVEAT),
        "the pixel caveat is filled for REDB, TECR, MCRA and COMO only, in data/aquatic_settings.csv and in the bundle (lead decision 1)")
  wb <- aq$settings[, c("site", "waterbody")]
  again <- climate_settings_aquatic(aq$normals, aq$climatology, wb)
  check(identical(again$setting, aq$settings$setting) && identical(again$rule, aq$settings$rule) &&
          length(unique(aq$settings$setting)) == 16L,
        "every aquatic site's setting is what the rules give for its own normals; all 16 settings are used")
  syca <- as.list(aq$normals[aq$normals$site == "SYCA", ])
  sy <- climate_setting(aq, "SYCA")
  check(identical(sy$setting, "aq_desert_stream") && grepl("winter-rain led", sy$setting_label) &&
          syca$share_oct_mar >= 0.65 && syca$share_jas <= 0.30 && syca$t_cold > 5 && syca$aridity < 0.5 &&
          identical(sy$fact, "Desert stream, winter-rain led: 68% of the year's precipitation falls October to March and 25% in July to September."),
        "Sycamore Creek classifies as a winter-rain led desert stream from its own pixel (68% October to March)")
  sp <- pri(aq, "SYCA", "swc_spc")
  check(identical(sp$driver[sp$tier == "lead"], "precip_winter") && identical(sp$driver[sp$tier == "second"], "precip_monsoon"),
        "at SYCA conductance leads with October to March precipitation; the monsoon is second")
  ins <- function(s) aq$settings$setting[aq$settings$site == s]
  check(all(vapply(c("BLWA", "FLNT", "TOMB"), ins, "") == "aq_large_river") && ins("TOOK") == "aq_arctic_lake" &&
          all(vapply(c("PRLA", "PRPO"), ins, "") == "aq_prairie_lake") && all(vapply(c("CRAM", "LIRO"), ins, "") == "aq_icecovered_lake") &&
          all(vapply(c("BARC", "SUGG"), ins, "") == "aq_warm_lake") && all(vapply(c("COMO", "WLOU", "BLDE"), ins, "") == "aq_snowmelt_stream") &&
          ins("ARIK") == "aq_dryland_stream" && ins("REDB") == "aq_mountain_dry_stream" && ins("MAYF") == "aq_southeast_stream",
        "the merged rules place the sites the two design notes disagreed on as proposed to the lead")

  # Cross-domain refusal, with the file to load instead (the terrestrial file's half is above).
  y_any <- data.frame(year = 2014:2025, value = as.numeric(1:12))
  e2 <- errmsg(climate_setting(aq, "SRER")); e5 <- errmsg(climate_driver_test(aq, "SYCA", "mammal_cpue", y_any))
  check(grepl("^SRER is a terrestrial site\\. Its weather is in data/climate\\.rds", e2) &&
          identical(e5, "mammal_cpue is measured at terrestrial sites; load data/climate.rds for it.") && is.null(climate_setting(aq, "ZZZZ")),
        "the aquatic file refuses a terrestrial code and a terrestrial response, naming the file to load")

  # Water year: the windows are taken inside the response's water year.
  mo <- aq$monthly[aq$monthly$site == "SYCA", ]
  wy_sum <- function(Y, months) sum(mo$precip_mm[(mo$year == Y - 1L & mo$month >= 10L & mo$month %in% months) |
                                                   (mo$year == Y & mo$month <= 9L & mo$month %in% months)])
  ser <- function(d) climate_driver_series(aq, "SYCA", d)
  check(isTRUE(all.equal(ser("precip_winter")$x[ser("precip_winter")$year == 2020], wy_sum(2020L, c(10:12, 1:3)), tolerance = 1e-6)) &&
          isTRUE(all.equal(ser("precip_wy")$x[ser("precip_wy")$year == 2020], wy_sum(2020L, 1:12), tolerance = 1e-6)) &&
          isTRUE(all.equal(ser("precip_monsoon")$x[ser("precip_monsoon")$year == 2020], wy_sum(2020L, 7:9), tolerance = 1e-6)),
        "for water year 2020 at SYCA the winter is October 2019 to March 2020 and the whole year October 2019 to September 2020")
  wyr <- 2015:2025
  spc <- data.frame(year = wyr, value = 500 - ser("precip_winter")$x[match(wyr, ser("precip_winter")$year)] / 2 + rep(c(-20, 20), length.out = length(wyr)))
  tw <- run(aq, "SYCA", "swc_spc", spc, explore = c(precip_wet_trop = 0L, temp_preseason = 0L, precip_spring = 0L), nperm = 500L)
  cw <- card(tw, "Conductance", "conductance")
  lead <- tw$links[tw$links$role == "lead", ]
  check(identical(tw$year_basis, "water_year") && setequal(tw$set_aside, c("precip_wet_trop", "temp_preseason")) &&
          !any(c("precip_wet_trop", "temp_preseason") %in% tw$links$driver) && "precip_spring" %in% tw$links$driver &&
          lead$driver == "precip_winter" && lead$n == length(wyr) && lead$r < -0.8 &&
          isTRUE(all.equal(lead$r, round(stats::cor(spc$value, ser("precip_winter")$x[match(wyr, ser("precip_winter")$year)]), 2))),
        "a water-year response pairs each water year with its own winter and sets aside windows that cross two water years")
  check(grepl("in water years with a wetter October to March", cw$driver) && grepl(sprintf("over %d water years, 2015 to 2025", length(wyr)), cw$driver),
        "the water-year card says water years")
  cw3 <- card(run(aq, "SYCA", "swc_spc", spc[1:3, ], nperm = 200L), "Conductance", "conductance")
  check(identical(cw3$caveat, "3 of 6 water years so far.") && !grepl("r = ", paste(cw3$driver, cw3$caveat)),
        "under six water years the card counts them and shows no r")
  ti <- run(aq, "SYCA", "inv_density", spc, explore = c(precip_wet_trop = 0L), nperm = 200L)
  check(identical(ti$year_basis, "calendar") && "precip_wet_trop" %in% ti$links$driver && !length(ti$set_aside),
        "a calendar-year aquatic response keeps every window")

  # The survey month at SYCA: bouts January to June follow the winter.
  e4m <- pri(aq, "SYCA", "inv_ept_share", 4L); e3m <- pri(aq, "SYCA", "inv_ept_share", 3L); e8m <- pri(aq, "SYCA", "inv_ept_share", 8L)
  check(identical(e4m$driver[e4m$tier == "lead"], "precip_winter") && identical(e3m$driver[e3m$tier == "lead"], "precip_winter") &&
          identical(e4m$driver[e4m$tier == "second"], "precip_monsoon") && identical(e4m$lag_years[e4m$tier == "second"], 1L) &&
          is.null(attr(e4m, "survey")$note),
        "Inverts at SYCA: a bout in March or April follows the winter; the monsoon of the year before stays second")
  check(identical(e8m$tier[e8m$driver == ""], "none") && grepl("seen in a spring survey", e8m$reason[e8m$tier == "none"]) &&
          identical(e8m$driver[e8m$tier == "second"], "precip_monsoon"),
        "an August bout at SYCA would state no same-year driver, keeping only the lagged monsoon row")

  # Aquatic cards: a lake states no driver, a snowmelt stream names peak snow water.
  cb <- card(run(aq, "BLWA", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  cc <- card(run(aq, "COMO", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  cp <- card(run(aq, "PRPO", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  check(cb$tier == "none" && identical(cb$caveat, "Waiting for NEON discharge or basin-mean precipitation.") &&
          grepl("^Expected main driver: Peak snow water \\(modelled\\)\\.", cc$driver) &&
          cp$tier == "none" && grepl("closed-basin prairie ponds", cp$driver),
        "a large river and a prairie lake state no driver; a snowmelt stream names peak snow water")
  pcards <- lapply(c("COMO", "MCRA", "REDB", "TECR"), function(s) card(run(aq, s, "inv_density", spc, nperm = 200L), "Density", "invertebrates"))
  check(all(vapply(pcards, function(x) identical(x$pixel_caveat, CLIMATE_AQUATIC_PIXEL_CAVEAT), logical(1))) &&
          identical(cc$pixel_caveat, CLIMATE_AQUATIC_PIXEL_CAVEAT) && is.null(cw$pixel_caveat) && is.null(cb$pixel_caveat) &&
          is.null(cp$pixel_caveat) && (!HAS_TERRESTRIAL || is.null(c1$pixel_caveat)),
        "the card prints the pixel caveat as one short line at COMO, MCRA, REDB and TECR, and at no other site")
} else skip("the aquatic bundle (data/climate_aquatic.rds not in this copy)")

# ---- the loader and the release check each app runs in CI (lead decision 6) ---------------------
# Without the table beside it, a weather file's own copy of the table counts only if it is this
# release's, so an app that does not publish data/driver_priors.csv shows no card rather than an
# older release's drivers.
if (HAS_TERRESTRIAL) {
  lone_t <- file.path(tempfile("lone"), "data"); dir.create(lone_t, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, "climate.rds"), lone_t))
  wl <- character(0)
  lt <- withCallingHandlers(climate_load(file.path(lone_t, "climate.rds")),
                            warning = function(w) { wl <<- c(wl, conditionMessage(w)); invokeRestart("muffleWarning") })
  as_built <- climate_load(file.path(lone_t, "climate.rds"), priors = NULL)
  check(is.null(lt) && length(wl) == 1L && grepl("is version 2026-12-1, not 2026-12-2, so no driver card is shown", wl, fixed = TRUE) &&
          identical(as_built$meta$priors_version, "2026-12-1"),
        "the terrestrial file without the table beside it shows no card and says why, rather than state 2026-12-1's drivers")
}
if (HAS_AQUATIC) {
  lone_a <- file.path(tempfile("lone"), "data"); dir.create(lone_a, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, "climate_aquatic.rds"), lone_a))
  la <- tryCatch(climate_load(file.path(lone_a, "climate_aquatic.rds")), warning = function(w) NULL)
  check(!is.null(la) && nrow(la$priors) == 69L && identical(la$meta$priors_version, "2026-12-2"),
        "the aquatic file, built with this release's table, still reads its own copy when the table beside it is missing")
}
RESP_OF <- c(terrestrial = "mammal_cpue", aquatic = "swc_spc")
ci_copy <- function(files) {
  d <- file.path(tempfile("cicheck"), "data"); dir.create(d, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, files), d))
  d
}
ci_err <- function(...) errmsg(climate_ci_check(...))
ok_here <- climate_ci_check(data_dir, KINDS, unname(RESP_OF[KINDS]), manifest = NULL)
check(identical(ok_here$priors_md5, CLIMATE_PRIORS_MD5) && identical(ok_here$priors_version, "2026-12-2") && all(KINDS %in% names(ok_here)),
      sprintf("climate_ci_check passes on this copy's table and %s weather", paste(KINDS, collapse = " and ")))
d_edit <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
q <- utils::read.csv(pri_path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
q$reason[1] <- paste(q$reason[1], "Edited.")
utils::write.csv(q, file.path(d_edit, "driver_priors.csv"), row.names = FALSE, na = "")
d_crlf <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
writeBin(charToRaw(paste0(paste(readLines(pri_path, encoding = "UTF-8"), collapse = "\r\n"), "\r\n")), file.path(d_crlf, "driver_priors.csv"))
check(grepl("driver_priors.csv is missing", ci_err(ci_copy(WFILE[[K1]]), K1, manifest = NULL), fixed = TRUE) &&
        !nzchar(errmsg(climate_read_priors(file.path(d_edit, "driver_priors.csv")))) &&
        grepl("is not the version 2026-12-2 table this layer was released with", ci_err(d_edit, K1, manifest = NULL), fixed = TRUE) &&
        !nzchar(ci_err(d_crlf, K1, manifest = NULL)) &&
        !identical(unname(tools::md5sum(file.path(d_crlf, "driver_priors.csv"))), CLIMATE_PRIORS_MD5),
      "the release check stops on a missing table and on an edited one that still passes its checks, and passes a copy with Windows line endings")
d_w <- ci_copy("driver_priors.csv")
e_missing_w <- ci_err(d_w, K1, manifest = NULL)
invisible(file.copy(file.path(data_dir, WFILE[[K1]]), file.path(d_w, WFILE[[K2]])))
d_ok <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
check(grepl(paste(WFILE[[K1]], "is missing"), e_missing_w, fixed = TRUE) &&
        grepl(sprintf("holds %s sites, not %s ones", K1, K2), ci_err(d_w, K2, manifest = NULL), fixed = TRUE) &&
        grepl(sprintf("%s is measured at %s sites", RESP_OF[[K2]], K2), ci_err(d_ok, K1, RESP_OF[[K2]], manifest = NULL), fixed = TRUE) &&
        grepl("fish_count is not a response this layer knows", ci_err(d_ok, K1, "fish_count", manifest = NULL), fixed = TRUE) &&
        grepl("kinds must be", ci_err(d_ok, "marine", manifest = NULL), fixed = TRUE),
      "it stops on a missing weather file, a file of the other kind, a response of the other kind, an unknown response and an unknown kind")
d_set <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
bx <- readRDS(file.path(d_set, WFILE[[K1]]))
labels_k1 <- names(if (K1 == "aquatic") CLIMATE_AQUATIC_SETTING_LABELS else CLIMATE_SETTING_LABELS)
bx$settings$setting[1] <- setdiff(labels_k1, bx$settings$setting[1])[1]
saveRDS(bx, file.path(d_set, WFILE[[K1]]))
check(grepl("holds settings that this layer's rules do not give for its own normals", ci_err(d_set, K1, manifest = NULL), fixed = TRUE),
      "it stops on a weather file whose settings this layer's rules do not give")
if (HAS_AQUATIC) {
  d_rules <- ci_copy(c("driver_priors.csv", "climate_aquatic.rds"))
  ba <- readRDS(file.path(d_rules, "climate_aquatic.rds")); ba$meta$settings_rules <- "2026-12-2 proposed"
  saveRDS(ba, file.path(d_rules, "climate_aquatic.rds"))
  check(grepl("was built with the aquatic setting rules 2026-12-2 proposed, not 2026-12-2", ci_err(d_rules, "aquatic", manifest = NULL), fixed = TRUE),
        "it stops on an aquatic file built with other setting rules")
}
d_m <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
mf <- file.path(dirname(d_m), "manifest.json")
listed <- function(paths) writeLines(c("{", "  \"files\": {", paste0("    \"", paths, "\": {\"checksum\": \"0\"}", c(rep(",", length(paths) - 1L), "")), "  }", "}"), mf)
listed(c("R/climate.R", paste0("data/", WFILE[[K1]])))
e_m <- ci_err(d_m, K1)
listed(c("R/climate.R", "data/driver_priors.csv", paste0("data/", WFILE[[K1]])))
m_ok <- climate_ci_check(d_m, K1)
check(grepl("^Driver cards may not show on Connect: ", e_m) && grepl("does not list data/driver_priors.csv,", e_m, fixed = TRUE) &&
        identical(m_ok$manifest, mf) && !nzchar(ci_err(d_m, K1, manifest = file.path(dirname(d_m), "absent.json"))),
      "it stops when manifest.json leaves out a file the cards need, since Connect publishes only what it lists, and passes once it is listed")
if (STAGING) {
  check(identical(unname(tools::md5sum(pri_path)), CLIMATE_PRIORS_MD5) && identical(CLIMATE_PRIORS_MD5, "3211b65ebb1fd9c91ed950845e0bf856") &&
          identical(unname(tools::md5sum(file.path(data_dir, "climate.rds"))), "7996ccc3a5c60d351502d88b960cac1c"),
        "release claims: data/driver_priors.csv is the table R/climate.R pins (md5 3211b65e), and data/climate.rds is byte for byte the 2026-12-1 file (md5 7996ccc3)")
} else skip("the byte-level release claims (staging only; an app copy checks content)")

# ---- every card and link made above ---------------------------------------------------------------
links_all <- do.call(rbind, lapply(ALL_LINKS, function(l) l[, c("n", "r", "tier")]))
check(!any(is.finite(links_all$r[links_all$n < 6])) && all(links_all$tier[links_all$n < 6] %in% c("too_few", "not_tested")),
      sprintf("no r under six pairs in any of the %d link rows made here", nrow(links_all)))
check(length(ALL_LINES) > (if (STAGING) 500L else if (HAS_TERRESTRIAL) 100L else 20L) && !any(grepl("P = ", ALL_LINES, fixed = TRUE)) &&
        !any(grepl("(^|[.!?] )[pP] ", ALL_LINES)) &&
        !any(grepl("p = under", ALL_LINES, fixed = TRUE)),
      sprintf("no card line contains \"P = \" or starts a sentence with a p-value (%d lines)", length(ALL_LINES)))
check(!any(grepl("\\b(drives|causes|explains)\\b", ALL_LINES, ignore.case = TRUE)) && !any(grepl("\u2014", ALL_LINES)) &&
        !any(grepl("\\bNA\\b|\\bNaN\\b|\\bInf\\b", ALL_LINES)),
      "no card line says drives, causes or explains, uses an em dash, or prints NA")

if (STAGING && length(skipped)) stop(sprintf("FAIL: %d checks skipped in the staging folder", length(skipped)), call. = FALSE)
cat(sprintf("\nAll %d climate checks passed%s.\n", passed,
            if (length(skipped)) sprintf("; %d skipped in this copy: %s", length(skipped), paste(skipped, collapse = "; ")) else ""))
