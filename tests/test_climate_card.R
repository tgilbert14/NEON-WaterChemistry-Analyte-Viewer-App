# The climate driver card on the Seasonal pattern tab (helpers.R: drv_*), run on
# the committed layer (R/climate.R, data/climate_aquatic.rds,
# data/driver_priors.csv) and the committed feed (data/annual_signals.rds):
#   - which yearly response each site offers, and the switch sites;
#   - the stated drivers at SYCA, the "no driver" cards at BLWA and PRPO;
#   - no r and no fit line under six water years, thin years never tested;
#   - the pixel caveat exactly where the layer gives one;
#   - the house wording rules on every line of every card.
# Results that move with each refresh (r, p, counts) are not pinned. Offline.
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
source(file.path("R", "climate.R"))

check <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)
CLIM <- climate_load("data/climate_aquatic.rds")
FEED <- readRDS("data/annual_signals.rds")
check(!is.null(CLIM), "data/climate_aquatic.rds did not load")
sites <- sort(unique(FEED$site), method = "radix")
check(setequal(sites, CLIMATE_AQUATIC_SITES), "the feed and the layer do not cover the same 34 aquatic sites")

# ---- which response each site offers ------------------------------------------
offered <- lapply(setNames(sites, sites), function(s) drv_responses(CLIM, s))
both <- names(offered)[lengths(offered) == 2L]
check(identical(both, c("BLDE", "COMO", "HOPB", "LECO", "LEWI", "MAYF", "POSE", "WALK", "WLOU")),
      paste("the switch sites changed:", paste(both, collapse = ", ")))
check(identical(offered$CRAM, "swc_doc"), "CRAM offers DOC only: its one stated driver")
check(all(vapply(offered[setdiff(sites, c(both, "CRAM"))], identical, logical(1), "swc_spc")),
      "every other site offers conductance alone")
check(identical(drv_default_response(c("swc_spc", "swc_doc"), "Ca"), "swc_spc") &&
        identical(drv_default_response(c("swc_spc", "swc_doc"), "DOC"), "swc_doc") &&
        identical(drv_default_response("swc_doc", "Ca"), "swc_doc") &&
        identical(drv_default_response("swc_spc", "DOC"), "swc_spc") &&
        is.null(drv_default_response(character(0), "DOC")),
      "the default: conductance, DOC while DOC is the analyte on screen and offered")

# ---- every card ------------------------------------------------------------------
cards <- list()
for (s in sites) for (r in offered[[s]]) {
  t <- drv_test(CLIM, FEED, s, r)
  check(!is.null(t), sprintf("%s %s: no test", s, r))
  cards[[paste(s, r)]] <- list(site = s, response = r, test = t, lines = drv_lines(t, r))
}
check(length(cards) == 34L + length(both), "one card per offered response")
lines_of <- function(cd) unlist(cd$lines[c("setting", "driver", "caveat", "note", "pixel_caveat")], use.names = FALSE)
for (cd in cards) {
  ln <- lines_of(cd); where <- paste(cd$site, cd$response)
  check(length(ln) >= 2L && all(nzchar(ln)), sprintf("%s: a card needs at least a setting and a driver line", where))
  check(all(validUTF8(ln)) && !any(Encoding(ln) == "unknown" & grepl("[^ -~]", ln, useBytes = TRUE)),
        sprintf("%s: card text is not marked UTF-8", where))
  check(!any(grepl(intToUtf8(0x2014), ln, fixed = TRUE, useBytes = TRUE)), sprintf("%s: an em dash", where))
  check(!any(grepl("\\b(drives?|driven|causes?|caused|explains?|explained)\\b", ln, ignore.case = TRUE, useBytes = TRUE)),
        sprintf("%s: a causal word", where))
  check(!any(grepl("P =|^p |[.] p ", ln, useBytes = TRUE)), sprintf("%s: p must be lower case and never start a sentence", where))
  check(!any(grepl("\\bNA\\b|NaN|Inf", ln, useBytes = TRUE)), sprintf("%s: NA, NaN or Inf in the text", where))
  links <- cd$test$links
  lead <- if (!is.null(links)) links[links$role == "lead", , drop = FALSE] else NULL
  if (is.null(lead) || !nrow(lead)) {
    check(identical(cd$lines$tier, "none") && grepl("^No weather driver is stated for ", cd$lines$driver) &&
            grepl("^Waiting for ", cd$lines$caveat), sprintf("%s: a site with no driver says so and what it waits for", where))
    next
  }
  # no r under six water years, and the card counts what it has
  if (lead$n < 6) {
    check(!any(grepl("r = ", ln, fixed = TRUE, useBytes = TRUE)) && all(is.na(links$r[links$n < 6])),
          sprintf("%s: an r under six water years", where))
    check(grepl("^([1-5] of 6|0 usable) water years so far\\.$", cd$lines$caveat),
          sprintf("%s: the waiting line", where))
  }
  # thin water years are never among the years tested
  f <- drv_feed_rows(FEED, cd$site, cd$response)
  thin_years <- f$year[f$thin]
  used <- as.integer(unlist(strsplit(paste(links$years, collapse = ","), ",", fixed = TRUE)))
  check(!any(used %in% thin_years), sprintf("%s: a thin water year was tested", where))
  check(all(used %in% f$year[!f$thin & is.finite(f$value)]), sprintf("%s: a tested year is not in the feed", where))
  # the scatter draws every paired year, thin ones marked; the filled ones are the test's
  cp <- drv_pairs(CLIM, FEED, cd$site, cd$response, cd$test)
  if (!is.null(cp)) {
    check(sum(!cp$m$thin) == lead$n, sprintf("%s: the filled points are not the tested years", where))
    check(all(cp$m$thin == (cp$m$response_year %in% thin_years)), sprintf("%s: thin marks", where))
    pos <- label_positions(cp$m$x, cp$m$y)
    check(length(pos) == nrow(cp$m) && all(pos %in% c("top center", "bottom center", "middle right", "middle left")),
          sprintf("%s: label positions", where))
  }
}

# ---- the sites the design note names --------------------------------------------
syca <- cards[["SYCA swc_spc"]]
check(grepl("^Desert stream", syca$lines$setting), "SYCA is a desert stream")
check(grepl("Expected main driver: October to March rain", syca$lines$driver, fixed = TRUE),
      "SYCA's expected main driver is October to March rain")
check(identical(syca$test$links$driver[syca$test$links$role == "second"], "precip_monsoon"),
      "SYCA's second stated driver is the July to September rain")
check(grepl("2022 reach move", syca$test$priors$waiting_for[syca$test$priors$tier == "lead"], fixed = TRUE),
      "SYCA's stated lead names the 2022 reach move among what it waits for")
check(grepl("Jan 2022 study reach move", FEED$note[FEED$site == "SYCA" & FEED$year == 2022L & FEED$signal == "swc_spc"],
            fixed = TRUE), "the feed notes the SYCA reach move in water year 2022")
blwa <- cards[["BLWA swc_spc"]]
check(identical(blwa$lines$tier, "none") &&
        identical(blwa$lines$caveat, "Waiting for NEON discharge or basin-mean precipitation."),
      "BLWA states no driver and waits for discharge or basin-mean precipitation")
prpo <- cards[["PRPO swc_spc"]]
check(identical(prpo$lines$tier, "none") && grepl("LaBaugh", prpo$test$none$source_label, fixed = TRUE),
      "PRPO states no driver and cites LaBaugh and others (2016)")
cram <- cards[["CRAM swc_doc"]]
check(grepl("October to September", cram$lines$driver, fixed = TRUE) &&
        grepl("Pace and Cole", cram$test$priors$source_label[cram$test$priors$tier == "lead"], fixed = TRUE),
      "CRAM's DOC card names October to September precipitation (Pace and Cole 2002)")

# ---- the pixel caveat, exactly where the layer gives one -------------------------
with_pixel <- sort(unique(vapply(Filter(function(cd) !is.null(cd$lines$pixel_caveat), cards),
                                 function(cd) cd$site, character(1))), method = "radix")
check(identical(with_pixel, c("COMO", "MCRA", "REDB", "TECR")),
      paste("the pixel caveat shows at", paste(with_pixel, collapse = ", ")))

# ---- under LANG=C the page gets real characters, not byte escapes ----------------
if (requireNamespace("htmltools", quietly = TRUE)) {
  minus <- Filter(function(cd) any(grepl(intToUtf8(0x2212), lines_of(cd), fixed = TRUE, useBytes = TRUE)), cards)
  if (length(minus)) {
    html <- as.character(htmltools::tags$p(minus[[1]]$lines$caveat))
    check(!grepl("<e2>", html, fixed = TRUE) && grepl(intToUtf8(0x2212), html, fixed = TRUE, useBytes = TRUE), "a minus sign reaches the page as a character")
  }
}

tiers <- table(vapply(cards, function(cd) cd$lines$tier, character(1)))
cat(sprintf("test_climate_card: OK (%d cards at %d sites; %s)\n", length(cards), length(sites),
            paste(sprintf("%s %d", names(tiers), as.integer(tiers)), collapse = ", ")))
