# The yearly signals feed, data/annual_signals.rds (contract
# neon-annual-signals-v1), behind the climate driver card:
#   1. the committed feed meets the contract;
#   2. it is what the committed bundle gives: rebuilt here and compared by
#      content (every column but value and effort identical, NA positions
#      identical, value and effort within 1e-6, attributes identical);
#   3. an independent recomputation of every row with dplyr from the rows the
#      app reads (water year, month-balanced median, months sampled, thin, with
#      the design eras taken from SAMPLING_NOTES rather than the script's table);
#   4. the design era table against SAMPLING_NOTES and the bundle: every
#      documented change to conductance or DOC is in it, and each one alters
#      the yearly number it leaves out;
#   5. the rules on small fixtures: water years, month balance, thin years,
#      below-detection years, design eras, dated notes, unfinished water years;
#   6. base rates on the committed feed.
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
# the design changes, from SAMPLING_NOTES: SYCA's reach move (60906) and the six
# lakes' pooled inlet and outlet samples (16402); a water year through the one
# the change falls in, with a sample from before the change, is left out
changes <- SAMPLING_NOTES[SAMPLING_NOTES$id %in% c("60906", "16402"), c("id", "site", "start")]
check(nrow(changes) == 2L, "SAMPLING_NOTES lacks change 60906 or 16402")
era_by_site <- do.call(rbind, lapply(seq_len(nrow(changes)), function(i)
  data.frame(site = strsplit(changes$site[i], "|", fixed = TRUE)[[1]], change = changes$start[i],
             stringsAsFactors = FALSE)))
check(!anyDuplicated(era_by_site$site), "a site with two design changes needs its own oracle")
oracle <- G |>
  filter(analyte %in% c("specificConductanceField", "DOC"), !implausible,
         !is.na(value) | belowDetection %in% 1L) |>
  mutate(mo = as.integer(format(collectDate, "%m")),
         wy = as.integer(format(collectDate, "%Y")) + (mo >= 10L),
         v = if_else(is.na(value), -Inf, value)) |>
  filter(as.Date(paste0(wy, "-09-30")) <= through) |>
  left_join(era_by_site, by = "site") |>
  group_by(site, analyte, wy, mo) |>
  summarise(m = median(v), bdl = mean(belowDetection %in% 1L) >= 0.5,
            pre = any(!is.na(change) & collectDate < change),
            post = any(!is.na(change) & collectDate >= change), .groups = "drop") |>
  group_by(site, analyte, wy) |>
  summarise(value = median(m), months = n(), below = mean(bdl) >= 0.5,
            early = any(pre), mixed = any(pre) & any(post), .groups = "drop") |>
  left_join(usual, by = "site") |>
  mutate(signal = if_else(analyte == "DOC", "swc_doc", "swc_spc"),
         thin = months < need | below | early,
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
# a year left out for its design era says so, "partly" where it mixes the two
reason_of <- setNames(ANNUAL_SIGNALS_ERAS$reason, ANNUAL_SIGNALS_ERAS$site)
for (i in which(joined$early)) {
  want <- paste0(if (joined$mixed[i]) "partly " else "", reason_of[[joined$site[i]]])
  check(want %in% strsplit(joined$note[i], "; ", fixed = TRUE)[[1]],
        sprintf("%s %s %d: the note does not say \"%s\"", joined$site[i], joined$signal[i], joined$year[i], want))
}
check(!any(grepl("partly|before the reach move|inlet and outlet", joined$note[!joined$early])),
      "a year in the later design era carries a design era note")

# ---- 4. the design era table against SAMPLING_NOTES and the bundle ------------
E <- ANNUAL_SIGNALS_ERAS
check(!anyDuplicated(E$site) && all(E$id %in% SAMPLING_NOTES$id), "ANNUAL_SIGNALS_ERAS: one row per site, each naming a SAMPLING_NOTES row")
for (i in seq_len(nrow(E))) {
  n <- SAMPLING_NOTES[SAMPLING_NOTES$id == E$id[i], ]
  check(E$site[i] %in% strsplit(n$site, "|", fixed = TRUE)[[1]], sprintf("%s is not a site of change %s", E$site[i], E$id[i]))
  check(identical(E$last_wy[i], water_year(n$start)),
        sprintf("%s: the earlier era must end with water year %d, the one change %s falls in", E$site[i], water_year(n$start), E$id[i]))
}
# every documented design, site or method change that reaches field conductance
# or DOC at a site has its row: a new one needs a decision here
touch <- SAMPLING_NOTES[SAMPLING_NOTES$kind %in% c("design", "site", "method") &
                          .notes_match(SAMPLING_NOTES$analyte, unname(ANNUAL_SIGNALS_ANALYTE)), ]
pairs_needed <- unlist(lapply(seq_len(nrow(touch)), function(i) {
  s <- strsplit(touch$site[i], "|", fixed = TRUE)[[1]]
  if (identical(s, "all")) s <- sort(unique(as.character(G$site)))
  paste(s, touch$id[i])
}))
check(setequal(pairs_needed, paste(E$site, E$id)),
      paste("documented changes to conductance or DOC and ANNUAL_SIGNALS_ERAS disagree:",
            paste(setdiff(union(pairs_needed, paste(E$site, E$id)), intersect(pairs_needed, paste(E$site, E$id))), collapse = ", ")))
# each change alters the yearly number it leaves out: samples of the response on
# both sides of it, and at the lakes fewer samples behind each sampling day
# after it (inlet and outlet no longer averaged in)
for (i in seq_len(nrow(E))) {
  start <- SAMPLING_NOTES$start[SAMPLING_NOTES$id == E$id[i]]
  for (a in unname(ANNUAL_SIGNALS_ANALYTE)) {
    x <- G[G$site == E$site[i] & G$analyte == a, , drop = FALSE]
    check(any(x$collectDate < start) && any(x$collectDate >= start),
          sprintf("%s %s: no samples on both sides of change %s", E$site[i], a, E$id[i]))
    if (identical(E$id[i], "16402"))
      check(mean(x$n_reps[x$collectDate < start]) > mean(x$n_reps[x$collectDate >= start]),
            sprintf("%s %s: the samples behind each day do not fall when inlet and outlet sampling ends", E$site[i], a))
  }
}
took <- G[G$site == "TOOK" & G$analyte == "specificConductanceField", , drop = FALSE]
check(mean(took$n_reps[took$collectDate < as.Date("2018-01-01")]) <= mean(took$n_reps[took$collectDate >= as.Date("2018-01-01")]),
      "TOOK, not in change log 16402, shows the lakes' fall in samples per day; review ANNUAL_SIGNALS_ERAS")

# ---- 5. the rules on fixtures -------------------------------------------------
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
# design eras: SYCA's reach move on 2022-01-26 falls in water year 2022, which
# mixes the two reaches and is left out "partly"; a full year before it is left
# out; the first year after it is tested. The reach move's dated note is not
# repeated beside the era note.
r7 <- fx("SYCA", c(sprintf("2021-%02d-15", 10:12), sprintf("2022-%02d-15", 1:9)), 400 + 1:12)
o7 <- annual_signals_one(r7, "SYCA", "swc_spc", need = 6L, usual = 8, through = sep30)
check(o7$thin && o7$note == "partly before the reach move of January 2022" && is.finite(o7$value),
      "the water year of the reach move is left out, partly before it, and keeps its value")
o7a <- annual_signals_one(fx("SYCA", sprintf("2021-%02d-15", 1:9), 400 + 1:9), "SYCA", "swc_spc",
                          need = 6L, usual = 8, through = sep30)
check(o7a$thin && o7a$note == "before the reach move of January 2022", "a water year before the reach move is left out")
o7b <- annual_signals_one(fx("SYCA", sprintf("2023-%02d-15", 1:9), 400 + 1:9), "SYCA", "swc_spc",
                          need = 6L, usual = 8, through = sep30)
check(!o7b$thin && o7b$note == "", "a water year after the reach move is tested")
o7c <- annual_signals_one(fx("SYCA", sprintf("2019-%02d-15", 1:4), 400 + 1:4), "SYCA", "swc_spc",
                          need = 6L, usual = 8, through = sep30)
check(o7c$thin && o7c$note == "4 of 8 usual months sampled (needs 6); before the reach move of January 2022",
      "a short year before the reach move gives both reasons")
# the lakes: water year 2018 with an October 2017 sample mixes the designs; one
# sampled only from January 2018 on is wholly the later design and is tested;
# TOOK is not in change log 16402
lake <- "while inlet and outlet samples were still pooled with the lake's"
o9 <- annual_signals_one(fx("CRAM", c("2017-10-15", sprintf("2018-%02d-15", 5:9)), 4 + (1:6) / 10, analyte = "DOC"),
                         "CRAM", "swc_doc", need = 5L, usual = 6, through = sep30)
check(o9$thin && o9$note == paste("partly", lake), "a lake's water year 2018 with a 2017 sample is left out, partly")
o9a <- annual_signals_one(fx("CRAM", sprintf("2018-%02d-15", 4:9), 4 + (1:6) / 10, analyte = "DOC"),
                          "CRAM", "swc_doc", need = 5L, usual = 6, through = sep30)
check(!o9a$thin && o9a$note == "", "a lake's water year sampled only after inlet and outlet sampling ended is tested")
o9b <- annual_signals_one(fx("CRAM", sprintf("2017-%02d-15", 4:9), 4 + (1:6) / 10, analyte = "DOC"),
                          "CRAM", "swc_doc", need = 5L, usual = 6, through = sep30)
check(o9b$thin && o9b$note == lake, "a lake's water year 2017 is left out")
o9c <- annual_signals_one(fx("TOOK", sprintf("2017-%02d-15", 4:9), 4 + (1:6) / 10, analyte = "DOC"),
                          "TOOK", "swc_doc", need = 5L, usual = 6, through = sep30)
check(!o9c$thin && o9c$note == "", "TOOK has no design era")
# dated notes: the COVID gap names a 2020 year short of months only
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

# ---- 6. base rates on the committed feed --------------------------------------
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
# the design eras leave out years only at their seven sites
era_rows <- grepl("before the reach move|inlet and outlet samples were still pooled", committed$note)
check(all(committed$thin[era_rows]) && setequal(unique(committed$site[era_rows]), ANNUAL_SIGNALS_ERAS$site),
      "design era notes outside the seven sites, or on a year not left out")

cat(sprintf("test_annual_signals: OK (%d rows, %d sites, water years %d to %d, %d thin, %d of them for an earlier design era)\n",
            nrow(committed), length(unique(committed$site)), min(committed$year), max(committed$year),
            sum(committed$thin), sum(era_rows)))
