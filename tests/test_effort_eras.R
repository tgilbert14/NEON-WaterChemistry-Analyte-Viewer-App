# Regression: the SAMPLING_NOTES era table and the estimators it drives
# (effort audit 2026-12: D1 post-change nutrient medians, D1 the correlation
# era flag, D2 the time-axis marks, D4 the month-balanced site median). Runs the
# committed bundle through the runtime unit contract and the app's plausibility
# gate (app.R data-load block). The facts move with each refresh, so each
# real-site check recomputes its expected value independently instead of pinning
# a number, and each changed estimator is checked on a site where the old and
# new values differ. Offline; helpers.R only loads dplyr + tidyr.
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
source(file.path("scripts", "water_unit_contract.R"))
source("helpers.R")

D <- apply_runtime_water_unit_contract(readRDS(file.path("data", "neon_swc.rds")))
CEIL_MAP <- ceiling_map(plausibility_ceilings(D$swc_long))
D$swc_long$implausible <- !is_plausible(D$swc_long$value, D$swc_long$analyte, CEIL_MAP,
                                        site = D$swc_long$site)
G <- D$swc_long |> filter(!implausible)
idx <- readRDS(file.path("data", "search_index.rds"))$per_site
NUTRIENTS <- c("NO3+NO2 - N", "NO2 - N", "NH4 - N", "Ortho - P", "TP", "TDP")
near <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-9))

# ---- 1. month-balanced median (D4) on toy series ----------------------------
# five January samples at 1 and two February samples at 10 and 12: the sample
# median is 1, the median of the monthly medians (1 and 11) is 6
d7 <- as.Date(c(sprintf("2020-01-%02d", 1:5), "2020-02-01", "2021-02-01"))
v7 <- c(1, 1, 1, 1, 1, 10, 12)
stopifnot(stats::median(v7) == 1, mb_median(v7, rep(0, 7), d7) == 6)
# a missing value is dropped; a blank non-detect ranks below every value
d3 <- as.Date(c("2020-01-01", "2020-01-02", "2020-02-01"))
d4 <- as.Date(c("2020-01-01", "2020-01-02", "2020-01-03", "2020-02-01"))
stopifnot(mb_median(c(NA, 3, 5), c(0, 0, 0), d3) == 4,
          is.na(mb_median(c(NA, NA, 5), c(1, 1, 0), d3)),        # falls among the blanks
          mb_median(c(NA, 2, 4, 5), c(1, 0, 0, 0), d4) == 3.5,   # January's median is 2
          is.na(mb_median(numeric(0), numeric(0), as.Date(character()))))

# ---- 2. the era table's lookups ----------------------------------------------
stopifnot(identical(median_era_start("NO2 - N"), as.Date("2019-07-01")),
          all(median_era_start(NUTRIENTS) == as.Date("2019-07-01")),
          is.na(median_era_start("Ca")), is.na(median_era_start("Fe")))
w_full <- as.Date(c("2014-01-01", "2026-01-01"))
stopifnot(identical(median_window("NO2 - N", w_full), as.Date(c("2019-07-01", "2026-01-01"))),
          identical(median_window("NO2 - N", as.Date(c("2020-01-01", "2026-01-01"))),
                    as.Date(c("2020-01-01", "2026-01-01"))),
          identical(median_window("NO2 - N", as.Date(c("2015-01-01", "2018-01-01"))),
                    as.Date(c("2015-01-01", "2018-01-01"))),
          identical(median_window("Ca", w_full), w_full))
# site rows reach only their site; site = character(0) keeps the network rows
stopifnot("60906" %in% sampling_notes_for("SYCA")$id,
          !"60906" %in% sampling_notes_for("WALK")$id,
          !"60906" %in% sampling_notes_for(character(0))$id,
          "17910" %in% sampling_notes_for(character(0))$id,
          # a window keeps a band it overlaps and a change that starts inside it
          identical(sampling_notes_for("SYCA", "Ca", "2021-06-01", "2026-01-01")$id, c("17910", "60906")),
          !length(sampling_notes_for("SYCA", "Ca", "2023-01-01", "2026-01-01")$id))

# Band edges: the Br, Cl, F window is crossed at either edge, not from inside.
br <- function(a, b) era_breaks_crossed("ARIK", "Br", as.Date(c(a, b)))
stopifnot(identical(br("2016-01-01", "2018-01-01"), "Br, Cl, F read-high window"),
          length(br("2018-01-01", "2023-01-01")) == 0L,
          identical(br("2023-01-01", "2024-06-01"), "Br, Cl, F read-high window"),
          length(br("2024-01-01", "2025-01-01")) == 0L)
# a site-scoped break needs the site; the network view never sees SYCA's move
stopifnot(identical(era_breaks_crossed("SYCA", "DIC", w_full), "Jan 2022 study reach move"),
          length(era_breaks_crossed(NULL, "DIC", w_full)) == 0L,
          length(era_breaks_crossed("WALK", "DIC", w_full)) == 0L)

# ---- 3. the site medians in the search index (D1, D4) -----------------------
# Recompute every row's new columns from the gated bundle with a separate
# implementation, then compare with the committed index.
mb_indep <- function(value, below, dates) {
  x <- tibble(v = ifelse(is.na(value) & below %in% 1, -Inf, value),
              mo = as.integer(format(dates, "%m"))) |> filter(!is.na(v))
  if (!nrow(x)) return(NA_real_)
  r <- x |> group_by(mo) |> summarise(m = stats::median(v), .groups = "drop") |>
    pull(m) |> stats::median()
  if (is.finite(r)) r else NA_real_
}
expect <- G |>
  mutate(post = !(analyte %in% NUTRIENTS) | collectDate >= as.Date("2019-07-01")) |>
  group_by(analyte, site) |>
  summarise(.groups = "drop",
            exp_mb = mb_indep(value[post], belowDetection[post], collectDate[post]),
            exp_post = if (analyte[1] %in% NUTRIENTS) nd_median(value[post], belowDetection[post]) else NA_real_,
            exp_n_post = if (analyte[1] %in% NUTRIENTS) sum(post) else NA_integer_,
            exp_pb_post = if (analyte[1] %in% NUTRIENTS && any(post))
              sum(belowDetection[post] %in% 1) / sum(post) else NA_real_)
chk <- inner_join(idx, expect, by = c("analyte", "site"))
stopifnot(nrow(chk) == nrow(idx), nrow(chk) == nrow(expect),
          near(chk$median_mb, chk$exp_mb), near(chk$median_post, chk$exp_post),
          identical(as.integer(chk$n_post), as.integer(chk$exp_n_post)),
          near(chk$pct_below_post, chk$exp_pb_post),
          all(is.na(chk$median_post[!chk$analyte %in% NUTRIENTS])))
# the plain sample median stays in `median`, over every sample
med_all <- G |> group_by(analyte, site) |>
  summarise(m = nd_median(value, belowDetection), .groups = "drop")
chk2 <- inner_join(idx, med_all, by = c("analyte", "site"))
stopifnot(near(chk2$median, chk2$m))

# D4 on a real site where the two differ: Como Creek field conductance, sampled
# most in snowmelt months, reads well above its sample median once every month
# counts equally (21.7 against 31.0 uS/cm in the 2026-10 bundle)
r <- idx[idx$analyte == "specificConductanceField" & idx$site == "COMO", ]
stopifnot(nrow(r) == 1L, is.finite(r$median_mb), is.finite(r$median),
          abs(r$median_mb / r$median - 1) > 0.10)
# and the network moves: most site medians change
stopifnot(mean(abs(idx$median_mb - idx$median) > 1e-12, na.rm = TRUE) > 0.5)

# D1 on a real site where the post-change median differs from the full one:
# Barco Lake nitrite, where the earlier method's higher detection limit set most
# of the record
r <- idx[idx$analyte == "NO2 - N" & idx$site == "BARC", ]
stopifnot(nrow(r) == 1L, is.finite(r$median_post), r$median_post < r$median,
          r$n_post < r$n, r$year_min_post >= 2019L)

# ---- 4. the correlation era flag (D1) ----------------------------------------
wide <- G |> select(site, collectDate, analyte, value) |>
  pivot_wider(names_from = analyte, values_from = value)
bdl <- G |> select(site, collectDate, analyte, belowDetection) |>
  pivot_wider(names_from = analyte, values_from = belowDetection, values_fn = max)
ct_for <- function(s, main, from = NULL, to = NULL) {
  w <- wide |> filter(site == s); b <- bdl |> filter(site == s)
  if (!is.null(from)) {
    w <- w |> filter(collectDate >= as.Date(from), collectDate <= as.Date(to))
    b <- b |> filter(collectDate >= as.Date(from), collectDate <= as.Date(to))
  }
  correlation_table(w |> select(-site), main, method = "spearman", min_n = 8,
                    bdl_site = b, site = s)
}
row_of <- function(ct, code) { r <- ct[ct$code == code, , drop = FALSE]; stopifnot(nrow(r) == 1L); r }

# Walker Branch nitrite and ammonium: correlated across the July 2019 method
# change, not within either side of it
full <- row_of(ct_for("WALK", "NO2 - N"), "NH4 - N")
pre  <- row_of(ct_for("WALK", "NO2 - N", "2010-01-01", "2019-06-30"), "NH4 - N")
post <- row_of(ct_for("WALK", "NO2 - N", "2019-07-01", "2030-01-01"), "NH4 - N")
stopifnot(full$spans_era, grepl("Jul 2019 lab method change", full$era, fixed = TRUE),
          grepl("spans the Jul 2019", full$flag, fixed = TRUE),
          !pre$spans_era, !post$spans_era, is.na(post$era),
          abs(full$spearman) > abs(pre$spearman) + 0.2,
          abs(full$spearman) > abs(post$spearman) + 0.2)
# a censored row keeps its censoring flag first (test_censoring_population.R)
if (isTRUE(full$heavy_censor)) stopifnot(grepl("^censored", full$flag))

# Sycamore Creek conductance: a pair sampled on both sides of the January 2022
# reach move is flagged; ANC, whose values end in March 2020, is not; the same
# pair after the move is not
syca <- ct_for("SYCA", "specificConductanceField")
stopifnot(row_of(syca, "DIC")$spans_era, !row_of(syca, "ANC")$spans_era,
          !row_of(ct_for("SYCA", "specificConductanceField", "2022-02-01", "2030-01-01"), "DIC")$spans_era)
# the era flag greys a row but leaves `reliable` (n and censoring, which the
# Predictor reads) as it was
for (ct in list(syca, ct_for("WALK", "NO2 - N"), ct_for("COMO", "specificConductanceField"))) {
  stopifnot(identical(ct$reliable, ct$n >= 8 & !ct$heavy_censor),
            identical(ct$spans_era, !is.na(ct$era)))
}

# ---- 5. time-axis marks and line breaks (D2) ----------------------------------
m <- time_marks("SYCA", "specificConductanceField", "2015-01-01", "2026-01-01")
stopifnot(all(c("60906", "17910") %in% m$id), !"37505" %in% m$id,
          m$type[m$id == "60906"] == "line", m$type[m$id == "17910"] == "band",
          all(nchar(m$label) <= 40))
# a line outside the window is not drawn; a band is clipped to the window
m <- time_marks("SYCA", "specificConductanceField", "2023-01-01", "2026-01-01")
stopifnot(!"60906" %in% m$id, !"17910" %in% m$id)
m <- time_marks("SYCA", "Ca", "2021-01-01", "2026-01-01")
stopifnot(m$x0[m$id == "17910"] == as.Date("2021-01-01"))
# OKSR's quarantine band covers the COVID band, so only the quarantine is drawn;
# beside SYCA both are, and the site-scoped labels name their site
m <- time_marks("OKSR", "Ca", "2015-01-01", "2026-01-01")
stopifnot("68004" %in% m$id, !"17910" %in% m$id)
m <- time_marks(c("OKSR", "SYCA"), "Ca", "2015-01-01", "2026-01-01", prefix_site = TRUE)
stopifnot(all(c("68004", "17910", "60906") %in% m$id),
          startsWith(m$label[m$id == "60906"], "SYCA \u00b7 "),
          startsWith(m$label[m$id == "68004"], "OKSR \u00b7 "),
          !grepl(" \u00b7 ", m$label[m$id == "17910"], fixed = TRUE))
# on a phone each mark shows a short tag; the full label leads its hover text
tg <- time_mark_tag(m)
stopifnot(identical(tg[m$id == "17910"], "2020\u201321"),
          identical(tg[m$id == "68004"], "OKSR \u00b7 2020\u201322"),
          identical(tg[m$id == "60906"], "SYCA \u00b7 Jan 2022"),
          all(nchar(tg) <= 16))
# the nutrient change is a line on nutrient charts
stopifnot("37505" %in% time_marks("WALK", "NO2 - N", "2015-01-01", "2026-01-01")$id)

# No line crosses a gap: at Blacktail Deer Creek the flood closure falls between
# two samples, and a break row (value NA) is inserted between them.
s <- G |> filter(site == "BLDE", analyte == "specificConductanceField") |>
  select(collectDate, value) |> arrange(collectDate)
straddles <- function(t) sum(t[-length(t)] < as.Date("2022-06-12") & t[-1] > as.Date("2022-10-31"))
stopifnot(straddles(s$collectDate) >= 1L)
b <- break_at_gaps(s, "BLDE", "specificConductanceField")
stopifnot(nrow(b) == nrow(s) + straddles(s$collectDate),
          !is.unsorted(b$collectDate))
# between the last sample before the closure and the first after it sits a break
before <- max(s$collectDate[s$collectDate < as.Date("2022-06-12")])
after  <- min(s$collectDate[s$collectDate > as.Date("2022-10-31")])
k <- which(b$collectDate > before & b$collectDate < after)
stopifnot(length(k) >= 1L, all(is.na(b$value[k])))
# a sample inside a gap band keeps the line whole; none inside it breaks the line
toy <- tibble(collectDate = as.Date(c("2020-01-01", "2020-06-01", "2022-03-01")), value = c(1, 2, 3))
stopifnot(nrow(break_at_gaps(toy, "WALK", "Ca")) == 3L)
b2 <- break_at_gaps(toy[-2, ], "WALK", "Ca")
stopifnot(nrow(b2) == 3L, is.na(b2$value[2]), b2$collectDate[2] == as.Date("2020-01-02"))

# A label that would run past the plot's right edge ends at its band's right
# edge (or at its line), so on a phone the "provisional" tag sits over its band
# instead of to the left of it; on a desktop it starts at the band.
if (requireNamespace("plotly", quietly = TRUE)) {
  w1 <- as.Date("2017-06-20"); w2 <- as.Date("2026-10-07")
  toy_built <- list(provisional_from = "2025-01-06")
  ann <- function(narrow) {
    p <- add_time_context(plotly::plot_ly(), "specificConductanceField", w1, w2,
                          built = toy_built, site = "SYCA", narrow = narrow)
    la <- p$x$layoutAttrs
    la[[length(la)]]$annotations
  }
  pick <- function(a) Filter(function(x) identical(x$text, "provisional"), a)[[1]]
  ph <- pick(ann(TRUE)); dk <- pick(ann(FALSE))
  stopifnot(identical(ph$xanchor, "right"), as.Date(ph$x) == w2,
            identical(dk$xanchor, "left"), as.Date(dk$x) == as.Date("2025-01-06"))
  # every label is anchored inside the window
  for (a in ann(TRUE)) stopifnot(as.Date(a$x) >= w1, as.Date(a$x) <= w2)
}

cat("test_effort_eras: OK\n")
