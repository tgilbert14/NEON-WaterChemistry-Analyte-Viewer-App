# The yearly signals feed, data/annual_signals.rds (contract
# neon-annual-signals-v1), behind the climate driver card:
#   1. the committed feed meets the contract;
#   2. it is what the committed bundle gives: rebuilt here and compared by
#      content (every column but value and effort identical, NA positions
#      identical, value and effort within 1e-6, attributes identical);
#   3. an independent recomputation of every row with dplyr from the rows the
#      app reads (water year, month-balanced median, months sampled, thin);
#   4. the rules on small fixtures: water years, month balance, thin years,
#      below-detection years, dated notes, unfinished water years;
#   5. base rates on the committed feed.
# The fix for 1 and 2 is: Rscript --vanilla scripts/build_annual_signals.R, then
# commit data/annual_signals.rds. Offline; helpers.R only loads dplyr + tidyr.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
repo_root <- if (length(file_arg)) {
  normalizePath(file.path(dirname(file_arg[[1]]), ".."), mustWork = TRUE)
} else {
  normalizePath(".", mustWork = TRUE)
}
old_wd <- setwd(repo_root)
on.exit(setwd(old_wd), add = TRUE)
suppressMessages({ library(dplyr); library(tidyr) })
source("helpers.R")
source(file.path("scripts", "annual_signals.R"))

FIX <- "Fix: Rscript --vanilla scripts/build_annual_signals.R and commit data/annual_signals.rds."
check <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)

# ---- 1. the committed feed meets the contract ---------------------------------
check(file.exists("data/annual_signals.rds"), paste("data/annual_signals.rds is missing.", FIX))
committed <- readRDS("data/annual_signals.rds")
bad <- annual_signals_contract_problems(committed)
check(!length(bad), paste0("data/annual_signals.rds breaks ", ANNUAL_SIGNALS_CONTRACT, ": ",
                           paste(bad, collapse = "; "), ". ", FIX))

# ---- 2. it is what the committed bundle gives ---------------------------------
bundle <- readRDS(file.path("data", "neon_swc.rds"))
rebuilt <- annual_signals_build(bundle)
check(!length(annual_signals_contract_problems(rebuilt)), "a fresh build breaks the contract")
by_name <- function(a) a[sort(names(a), method = "radix")]
diffs <- character(0)
if (!identical(dim(committed), dim(rebuilt))) {
  diffs <- c(diffs, sprintf("dimensions %s vs %s", paste(dim(committed), collapse = "x"),
                            paste(dim(rebuilt), collapse = "x")))
} else {
  for (k in setdiff(names(committed), c("value", "effort")))
    if (!identical(committed[[k]], rebuilt[[k]])) diffs <- c(diffs, sprintf("column %s", k))
  if (!identical(is.na(committed$value), is.na(rebuilt$value))) diffs <- c(diffs, "NA positions in value")
  for (k in c("value", "effort")) {
    ok <- !is.na(committed[[k]]) & !is.na(rebuilt[[k]])
    m <- if (any(ok)) max(abs(committed[[k]][ok] - rebuilt[[k]][ok])) else 0
    if (m > 1e-6) diffs <- c(diffs, sprintf("%s differs by up to %.3g", k, m))
  }
}
if (!identical(by_name(attributes(committed)[setdiff(names(attributes(committed)), "row.names")]),
               by_name(attributes(rebuilt)[setdiff(names(attributes(rebuilt)), "row.names")])))
  diffs <- c(diffs, "attributes")
check(!length(diffs), paste0("data/annual_signals.rds is not what the committed bundle gives (",
                             paste(diffs, collapse = "; "), "). ", FIX))
check(identical(attr(committed, "data_through"), substr(as.character(bundle$built$data_through), 1, 10)),
      "the feed's data_through is not the bundle's")

# ---- 3. an independent recomputation of every row -----------------------------
# The app's rows (app.R data block), then plain dplyr: water year by month, the
# usual count from calendar-year visits, month medians with blank non-detects
# lowest, and the thin rule. Written apart from scripts/annual_signals.R.
D <- apply_runtime_water_unit_contract(bundle)
CEIL <- ceiling_map(plausibility_ceilings(D$swc_long))
G <- D$swc_long
G$implausible <- !is_plausible(G$value, G$analyte, CEIL, site = G$site)
through <- as.Date(substr(as.character(bundle$built$data_through), 1, 10))
usual <- G |>
  mutate(cy = as.integer(format(collectDate, "%Y")), mo = as.integer(format(collectDate, "%m"))) |>
  distinct(site, cy, mo) |>
  group_by(site) |>
  summarise(usual = if (any(cy %in% c(2018:2019, 2021:2025))) median(table(cy[cy %in% c(2018:2019, 2021:2025)])) else median(table(cy)),
            .groups = "drop") |>
  mutate(need = ceiling(0.75 * usual))
oracle <- G |>
  filter(analyte %in% c("specificConductanceField", "DOC"), !implausible,
         !is.na(value) | belowDetection %in% 1L) |>
  mutate(mo = as.integer(format(collectDate, "%m")),
         wy = as.integer(format(collectDate, "%Y")) + (mo >= 10L),
         v = if_else(is.na(value), -Inf, value)) |>
  filter(as.Date(paste0(wy, "-09-30")) <= through) |>
  group_by(site, analyte, wy, mo) |>
  summarise(m = median(v), bdl = mean(belowDetection %in% 1L) >= 0.5, .groups = "drop") |>
  group_by(site, analyte, wy) |>
  summarise(value = median(m), months = n(), below = mean(bdl) >= 0.5, .groups = "drop") |>
  left_join(usual, by = "site") |>
  mutate(signal = if_else(analyte == "DOC", "swc_doc", "swc_spc"),
         thin = months < need | below,
         value = if_else(is.finite(value), value, NA_real_))
joined <- merge(as.data.frame(committed), as.data.frame(oracle), by.x = c("site", "year", "signal"),
                by.y = c("site", "wy", "signal"), all = TRUE, suffixes = c("", ".o"))
check(nrow(joined) == nrow(committed) && nrow(joined) == nrow(oracle),
      "the feed and the independent recomputation do not have the same site, year and signal rows")
check(identical(is.na(joined$value), is.na(joined$value.o)), "the recomputation disagrees on which values are undefined")
ok <- !is.na(joined$value)
check(max(abs(joined$value[ok] - joined$value.o[ok])) < 1e-6, "the recomputation disagrees on a value")
check(all(joined$effort == joined$months), "the recomputation disagrees on months sampled")
check(identical(joined$thin, joined$thin.o), "the recomputation disagrees on a thin flag")

# ---- 4. the rules on fixtures -------------------------------------------------
check(identical(water_year(as.Date(c("2019-09-30", "2019-10-01", "2020-12-31", "2021-01-01"))),
                c(2019L, 2020L, 2021L, 2021L)), "water_year(): October to September, named by its end")
fx <- function(site, dates, value, below = 0L, analyte = "specificConductanceField", implausible = FALSE)
  data.frame(site = site, analyte = analyte, collectDate = as.Date(dates), value = value,
             belowDetection = as.integer(below), implausible = implausible, stringsAsFactors = FALSE)
sep30 <- as.Date("2030-12-31")
# month balance: five October samples at 1, one sample in each of November and
# December at 10 and 12. The pooled median is 1; the monthly medians are 1, 10
# and 12, so the year's value is 10.
r1 <- fx("AAAA", c(sprintf("2019-10-%02d", 1:5), "2019-11-01", "2019-12-01"), c(1, 1, 1, 1, 1, 10, 12))
o1 <- annual_signals_one(r1, "AAAA", "swc_spc", need = 2L, usual = 3, through = sep30)
check(nrow(o1) == 1L && o1$year == 2020L && o1$value == 10 && o1$effort == 3 && !o1$thin && o1$note == "",
      "month balance: each sampled month counts once")
# thin by months: 8 of 12 sampled, 9 needed
r2 <- fx("AAAA", sprintf("2023-%02d-15", 1:8), 100 + 1:8)
o2 <- annual_signals_one(r2, "AAAA", "swc_spc", need = 9L, usual = 12, through = sep30)
check(o2$thin && o2$note == "8 of 12 usual months sampled (needs 9)" && is.finite(o2$value),
      "a short water year is thin, keeps its value and says why")
# below detection: three of four months mostly below detection, two with blank
# values; the value falls among the blank non-detects, so it is undefined
r3 <- fx("AAAA", c("2022-01-05", "2022-01-20", "2022-02-05", "2022-03-05", "2022-04-05"),
         c(NA, 0.3, NA, 0.2, 2), below = c(1, 1, 1, 1, 0), analyte = "DOC")
o3 <- annual_signals_one(r3, "AAAA", "swc_doc", need = 3L, usual = 4, through = sep30)
check(o3$thin && is.na(o3$value) && o3$note == "below detection in 3 of 4 sampled months",
      "a year mostly below detection is thin, with no value substituted")
# one below-detection month of four, with a value: still a number, not thin
r4 <- fx("AAAA", c("2022-01-05", "2022-02-05", "2022-03-05", "2022-04-05"), c(0.2, 1, 2, 3),
         below = c(1, 0, 0, 0), analyte = "DOC")
o4 <- annual_signals_one(r4, "AAAA", "swc_doc", need = 3L, usual = 4, through = sep30)
check(!o4$thin && o4$value == 1.5, "a single below-detection month does not make a year thin")
# implausible values and missing values that are not non-detects are left out
r5 <- rbind(fx("AAAA", sprintf("2023-%02d-15", 1:3), c(50, 60, 70)),
            fx("AAAA", "2023-04-15", 0.03, implausible = TRUE),
            fx("AAAA", "2023-05-15", NA))
o5 <- annual_signals_one(r5, "AAAA", "swc_spc", need = 3L, usual = 3, through = sep30)
check(o5$effort == 3 && o5$value == 60, "implausible and missing values are not counted")
# an unfinished water year has no row: data through 2026-11-17 ends WY 2026
r6 <- fx("AAAA", c("2025-11-15", "2026-08-15", "2026-10-15"), c(1, 2, 3))
o6 <- annual_signals_one(r6, "AAAA", "swc_spc", need = 1L, usual = 2, through = as.Date("2026-11-17"))
check(identical(o6$year, 2026L), "the water year under way at data_through has no row")
o6b <- annual_signals_one(r6, "AAAA", "swc_spc", need = 1L, usual = 2, through = as.Date("2026-09-29"))
check(nrow(o6b) == 0L, "a water year that ends after data_through has no row")
# dated notes: the SYCA reach move names WY 2022; the COVID gap names a 2020
# year short of months only
r7 <- fx("SYCA", c(sprintf("2021-%02d-15", 10:12), sprintf("2022-%02d-15", 1:9)), 400 + 1:12)
o7 <- annual_signals_one(r7, "SYCA", "swc_spc", need = 6L, usual = 8, through = sep30)
check(!o7$thin && o7$note == "Jan 2022 study reach move", "the reach move is noted in water year 2022")
r8 <- fx("BBBB", sprintf("2020-%02d-15", c(1, 2, 5, 7, 8, 9)), 1:6)
o8 <- annual_signals_one(r8, "BBBB", "swc_spc", need = 9L, usual = 12, through = sep30)
check(o8$thin && o8$note == "6 of 12 usual months sampled (needs 9); 2020 to 2021: COVID, fewer visits",
      "a thin 2020 water year names the COVID gap")
o8b <- annual_signals_one(r8, "BBBB", "swc_spc", need = 6L, usual = 8, through = sep30)
check(!o8b$thin && o8b$note == "", "a full 2020 water year names no gap")
# the usual count: calendar months with any sample over 2018 to 2025 without
# 2020; 12 need 9, 8 need 6, 6 need 5
vis <- function(site, years, months) {
  g <- expand.grid(y = years, m = months)
  data.frame(site = site, collectDate = as.Date(sprintf("%d-%02d-10", g$y, g$m)), stringsAsFactors = FALSE)
}
u <- annual_signals_usual_months(rbind(vis("AAAA", c(2018:2019, 2021:2025), 1:12), vis("AAAA", 2020, 1:2),
                                       vis("BBBB", c(2018:2019, 2021:2025), 3:10),
                                       vis("CCCC", c(2018:2019, 2021:2025), 5:10)))
check(identical(u$usual, c(12, 8, 6)) && identical(u$need, c(9L, 6L, 5L)),
      "usual months: 12 need 9, 8 need 6, 6 need 5, and 2020 is left out")

# ---- 5. base rates on the committed feed --------------------------------------
# A thin share of 0% or above 50% would mean the rule or the effort count broke.
for (s in names(ANNUAL_SIGNALS_ANALYTE)) {
  x <- committed[committed$signal == s, , drop = FALSE]
  share <- mean(x$thin)
  check(share > 0 && share < 0.5, sprintf("%s: %.0f%% of water years are thin", s, 100 * share))
  check(all(x$effort >= 1 & x$effort <= 12), sprintf("%s: months sampled outside 1 to 12", s))
  # every site in the bundle with the analyte has a row
  have <- sort(unique(G$site[G$analyte == ANNUAL_SIGNALS_ANALYTE[[s]] & !G$implausible]), method = "radix")
  check(identical(sort(unique(x$site), method = "radix"), have), sprintf("%s: a site is missing", s))
}
v <- committed$value[committed$signal == "swc_spc"]
check(all(is.na(v) | (v > 0.5 & v < 20000)), "a yearly conductance outside 0.5 to 20,000 uS/cm")
v <- committed$value[committed$signal == "swc_doc"]
check(all(is.na(v) | (v >= 0 & v < 200)), "a yearly DOC outside 0 to 200 mg/L")
check(max(committed$year) <= as.integer(format(through, "%Y")), "a water year after data_through")

cat(sprintf("test_annual_signals: OK (%d rows, %d sites, water years %d to %d, %d thin)\n",
            nrow(committed), length(unique(committed$site)), min(committed$year), max(committed$year),
            sum(committed$thin)))
