#======================================================================
# NEON Surface Water Chemistry — Analyte Viewer  (v3, bslib rebuild)
# Timothy Gilbert · rebuilt 2026
#
# Real NEON SWC data (DP1.20093.001) is precomputed into data/neon_swc.rds
# (see scripts/precompute_neon_data.R) and loaded once below — no runtime
# neonUtilities pulls. UI: bslib. Charts: plotly. Stats: honest (n shown,
# Spearman default, CI bands, real STL seasonal decomposition).
#======================================================================
suppressWarnings(suppressMessages({
  library(shiny); library(bslib); library(bsicons)
  library(dplyr); library(tidyr); library(readr); library(lubridate)
  library(plotly); library(DT); library(ggplot2); library(shinycssloaders)
  library(leaflet)   # site picker (suite standard: tile basemap + circleMarkers)
  library(shinyjs)   # map-first splash: show/hide("splash") / show/hide("mainTabsWrap")
}))
source("helpers.R")
# The shared climate layer (NEON suite, version in CLIMATE_PRIORS_VERSION). It is
# copied byte for byte and never edited here; a change comes as a new version.
source("R/climate.R")

# ---- basemap --------------------------------------------------------------
# CARTO watermarks unauthenticated basemaps.cartocdn.com raster tiles ("API KEY
# REQUIRED", since 2026-08-26; suite record: NEON-Driver-Cascade
# docs/SUITE-BASEMAP-INCIDENT-2026-08.md). The key rides in the tile URL, so it
# is a public rate-limited identifier, not a credential; Sys.getenv keeps it out
# of git and makes rotation a Connect Cloud setting. addProviderTiles() cannot
# carry it (the bundled CartoDB template has no {apikey} slot), hence addTiles().
# Accepts either a leaflet provider name or a CARTO variant, so ui.R basemap
# choices stay exactly as they are and any non-CARTO provider passes straight
# through. Without a usable key it falls back to Esri's keyless grey canvas —
# clean, but content-free past z16 at rural sites, so the cap keeps zoom honest.
add_suite_basemap <- function(map, basemap = "light_all", noWrap = FALSE) {
  variant <- switch(basemap,
    "light_all" = ,
    "CartoDB.Positron" = "light_all",
    "dark_all" = ,
    "CartoDB.DarkMatter" = "dark_all",
    NULL)
  if (is.null(variant))
    return(leaflet::addProviderTiles(map, basemap,
      options = leaflet::providerTileOptions(noWrap = noWrap)))
  # Connect Cloud's Variables field stores whatever was pasted, newline and all.
  # A *missing* key gives CARTO's watermark; a *malformed* one interpolates a
  # stray character straight into the tile URL and the basemap goes silently
  # blank instead. So trim the value and require it to look like a CARTO key --
  # anything else falls through to a basemap that works rather than to no map.
  key <- trimws(Sys.getenv("CARTO_BASEMAP_KEY", ""))
  if (grepl("^[A-Za-z0-9_-]+$", key)) {
    leaflet::addTiles(map,
      urlTemplate = sprintf(
        "https://{s}.basemaps.cartocdn.com/%s/{z}/{x}/{y}{r}.png?key=%s", variant, key),
      attribution = paste(
        '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors',
        '&copy; <a href="https://carto.com/attributions">CARTO</a>'),
      options = leaflet::tileOptions(subdomains = "abcd", maxZoom = 20, noWrap = noWrap))
  } else {
    message(sprintf(
      "[basemap] CARTO_BASEMAP_KEY is %s; serving the Esri grey canvas instead.",
      if (nzchar(key)) "set but not a well-formed key" else "unset"))
    leaflet::addTiles(map,
      urlTemplate = sprintf(
        "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_%s_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        if (identical(variant, "dark_all")) "Dark" else "Light"),
      attribution = 'Tiles &copy; Esri &middot; Esri, HERE, Garmin, &copy; OpenStreetMap contributors',
      options = leaflet::tileOptions(maxNativeZoom = 16, maxZoom = 19, noWrap = noWrap))
  }
}

options(shiny.sanitize.errors = TRUE)                 # never leak a raw R error to the page
shinyOptions(cache = cachem::cache_disk(file.path(tempdir(), "neon-cache"), max_size = 50 * 1024^2))

# Sorted by code point (method = "radix"), the order manifest.json's keys and
# the receipt checks (jq sort_by) use; a locale sort would put "R/climate.R"
# after "data/...".
WATER_RUNTIME_FILES <- sort(c(
  "app.R", "helpers.R", "scripts/water_unit_contract.R", "R/climate.R",
  "data/annual_signals.rds", "data/climate_aquatic.rds", "data/codebook.csv",
  "data/driver_priors.csv", "data/neon_swc.rds", "data/search_index.rds",
  "www/dialog-focus.js", "www/pincards.js", "www/vendor/html-to-image-1.11.11.js"
), method = "radix")
WATER_RUNTIME_RECEIPT <- paste(
  unname(tools::md5sum(WATER_RUNTIME_FILES)), collapse = "."
)

## ---- Pin cards + PNG export (www/pincards.js) ---------------------------
# A .wc-pinnable box holds one plotly chart; pins and leader lines live inside
# it, so html-to-image captures them. The toolbar sits OUTSIDE the box: a node
# the capture filter drops collapses its space, which would shift the chart up
# under the absolutely positioned pins in the PNG.
wc_pin_box <- function(facet, chart) {
  div(class = "wc-pin-wrap",
    div(class = "wc-pin-toolbar", role = "toolbar", `aria-label` = "Pinned cards",
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                  `data-wc-action` = "clear",
                  title = "Remove every pinned card",
                  bs_icon("x-circle"), " Clear pins"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                  `data-wc-action` = "save-chart",
                  bs_icon("camera"), " Save chart with pins (PNG)"),
      tags$span(class = "scope-note wc-pin-hint", "Tap a point to pin its values.")),
    div(class = "wc-pinnable", `data-wc-facet` = facet, chart))
}
# versioned so a redeploy never serves a stale cached copy of the script
wc_asset <- function(path) {
  paste0(path, "?v=", substr(unname(tools::md5sum(file.path("www", path))), 1, 10))
}
# suite QC alias: the excluded (plausibility-gated) rows for one site. Reads
# EXCLUDED_EXTREMES, which the data-load block below defines.
chem_qc <- function(site) {
  EXCLUDED_EXTREMES[EXCLUDED_EXTREMES$site %in% site, , drop = FALSE]
}

## ---- Data (loaded once, shared across sessions) --------------------------
D <- readRDS("data/neon_swc.rds")
D <- apply_runtime_water_unit_contract(D)
message(sprintf(
  paste0("[unit-contract] %d collapsed rows (%d represented source rows) ",
         "quarantined, of which %d rows (%d source rows) are the USGS_NWQA ",
         "Fe/Mn value quarantine; %d registered missing labels filled."),
  D$built$n_runtime_unit_rows_excluded,
  D$built$n_runtime_unit_source_rows_excluded,
  D$built$n_runtime_value_quarantine_rows_excluded,
  D$built$n_runtime_value_quarantine_source_rows_excluded,
  D$built$n_runtime_unit_labels_rewritten
))

## ---- App-side input QC (expert-review findings, applied at load — NO bundle
##      rebuild) -------------------------------------------------------------
# Three input controls are applied once here against the in-memory long frame so
# EVERY downstream reactive (fits, STL, glm, map mean, exports, dictionary)
# inherits them:
#   (1) The shared fail-closed unit contract above removes exact registered
#       legacy mismatch identities and fills only registered missing labels.
#       Numeric values are never rescaled.
#   (2) Plausibility gate — flag values above the per-analyte ceiling so a lone
#       artifact (ANC 927, Fe 931) never drives a fit/STL/glm/map mean.
#   (3) Censoring rate per analyte (already in analyte_meta) — surfaced via click.
CANON_MAP  <- canonical_units(D$swc_long)
CEIL_TBL   <- plausibility_ceilings(D$swc_long)
CEIL_MAP   <- ceiling_map(CEIL_TBL)

# (1) reassert the reviewed target onto every retained row (axis/hover/export)
D$swc_long$units <- unname(CANON_MAP[D$swc_long$analyte]) %|na|% D$swc_long$units
# (2) flag plausibility on the long frame; keep the value for the audit marker,
#     but NULL it out of the wide matrix the fits/means/STL/glm read from.
D$swc_long$implausible <- !is_plausible(D$swc_long$value, D$swc_long$analyte, CEIL_MAP,
                                        site = D$swc_long$site)
# table of excluded extremes, for the clickable audit marker (small, never inline).
# The ceiling shown is the SITE-aware one where it applies (high-variance analytes),
# so a saline site like PRPO is judged against its own range, not the pooled one.
.ceil_for <- function(an, st) {
  key <- paste(an, st, sep = "\r")
  sc  <- unname(CEIL_MAP$site[key])
  ifelse(!is.na(sc), sc, unname(CEIL_MAP$global[an]))
}
EXCLUDED_EXTREMES <- D$swc_long |>
  dplyr::filter(implausible) |>
  dplyr::transmute(site, collectDate, analyte,
                   display = analyte_display(analyte), value,
                   units = unname(CANON_MAP[analyte]) %|na|% units,
                   ceiling = .ceil_for(analyte, site),
                   # every gated row, with why: the data-derived ceiling, or the
                   # physical range of a field-probe analyte (PLAUSIBLE_RANGE)
                   reason = ifelse(!in_physical_range(value, analyte),
                                   "outside the physical range", "above the analyte ceiling")) |>
  dplyr::arrange(dplyr::desc(value))
# Surface (not hide) any high-variance-analyte rows the gate trimmed, so a
# legitimately extreme site is auditable. With the site-aware gate, PRPO's
# saline conductance now stays IN; this records what (if anything) was trimmed.
PRPO_TRIMMED <- EXCLUDED_EXTREMES |>
  dplyr::filter(site == "PRPO", analyte %in% c("specificConductanceField","specificConductance","TDS","Na","Cl","SO4"))
message(sprintf("[plausibility] %d implausible rows excluded total (%d above the analyte ceiling, %d outside the physical range); %d are PRPO high-variance grabs (site-aware gate keeps genuine saline values).",
                nrow(EXCLUDED_EXTREMES), sum(EXCLUDED_EXTREMES$reason == "above the analyte ceiling"),
                sum(EXCLUDED_EXTREMES$reason == "outside the physical range"), nrow(PRPO_TRIMMED)))
# (2) rebuild the wide matrix from the PLAUSIBLE long rows only — this is the
#     single chokepoint every stats tab + the map mean pivot through, so one
#     edit here gates fit_lm / stl / glm / the choropleth colorbar at once.
D$swc_wide <- D$swc_long |>
  dplyr::filter(!implausible) |>
  dplyr::select(site, collectDate, analyte, value) |>
  tidyr::pivot_wider(names_from = analyte, values_from = value)
# (3) the matching below-detection matrix (same gate, same site/date grain), so
#     correlation censoring is measured per site on the pair's own samples
#     rather than borrowed from the network-wide CENSOR_MAP (audit item 20).
D$bdl_wide <- D$swc_long |>
  dplyr::filter(!implausible) |>
  dplyr::select(site, collectDate, analyte, belowDetection) |>
  tidyr::pivot_wider(names_from = analyte, values_from = belowDetection, values_fn = max)
# (1)+(3) add a real censored fraction to the already reconciled analyte metadata.
D$analyte_meta <- D$analyte_meta |>
  dplyr::mutate(units = unname(CANON_MAP[analyte]) %|na|% units,
                pct_below = ifelse(is.finite(n) & n > 0, n_below / n, NA_real_))
# (3) per-analyte below-detection fraction, for the correlation down-weighting +
#     the clickable censoring note (Br 57%, Mn/Fe/F ~34-39% below DL).
CENSOR_MAP <- setNames(D$analyte_meta$pct_below, D$analyte_meta$analyte)
# Sampling effort per site and year, for "How this site was sampled": dates with
# an external-lab (grab) sample, the calendar months they cover, and the most
# dates in any one month (flow-event and snowmelt sampling bunch up). Counted on
# every bundled row, gated or not: effort is about visits, not values.
SITE_EFFORT <- D$swc_long |>
  dplyr::filter(source == "External Lab") |>
  dplyr::distinct(site, collectDate) |>
  dplyr::mutate(year = as.integer(format(collectDate, "%Y")),
                month = as.integer(format(collectDate, "%m"))) |>
  dplyr::group_by(site, year) |>
  dplyr::summarise(dates = dplyr::n(), months = dplyr::n_distinct(month),
                   busiest = max(tabulate(month, nbins = 12L)), .groups = "drop") |>
  dplyr::arrange(site, year)

## ---- Search-the-network index (small, precomputed, loaded once) -----------
# data/search_index.rds is built by scripts/build_search_index.R from the SAME
# committed bundle + the SAME plausibility gate applied above, so a threshold
# query returns exactly the sites the map mean / stats tabs would. Loaded once,
# filtered in memory — instant, no live fetch. If it is missing (older bundle),
# the Search tab degrades gracefully to an empty catalogue.
SEARCH_IDX <- tryCatch(readRDS("data/search_index.rds"), error = function(e) NULL)
SEARCH_PS  <- if (!is.null(SEARCH_IDX)) SEARCH_IDX$per_site else NULL
# TRUE when the index carries the month-balanced median (effort audit 2026-12,
# D4); an index built before it falls back to the plain sample median, and the
# Search wording says which one it shows.
SEARCH_MB  <- !is.null(SEARCH_PS) && "median_mb" %in% names(SEARCH_PS)
# analyte picker choices, labelled with the display name + unit, ordered by data volume
SEARCH_ANALYTE_CHO <- if (!is.null(SEARCH_IDX)) {
  a <- SEARCH_IDX$analytes
  lab <- ifelse(nzchar(a$pretty %|na|% ""), paste0(a$display, " (", a$pretty, ")"), a$display)
  setNames(a$analyte, lab)
} else character(0)
SEARCH_DEF_ANALYTE <- if (length(SEARCH_ANALYTE_CHO)) {
  if ("specificConductanceField" %in% SEARCH_ANALYTE_CHO) "specificConductanceField" else unname(SEARCH_ANALYTE_CHO[1])
} else ""

## ---- This site's climate driver (loaded once) ------------------------------
# Each aquatic site's own Daymet pixel and the stated driver table
# (data/climate_aquatic.rds, data/driver_priors.csv, read by climate_load()),
# and the yearly conductance and DOC (data/annual_signals.rds, built from the
# committed bundle by scripts/build_annual_signals.R). A missing or failing file
# hides the card and logs why; nothing else in the app reads them.
CLIM <- tryCatch(climate_load("data/climate_aquatic.rds"), error = function(e) {
  message("[climate] data/climate_aquatic.rds did not load, so no driver card is shown: ", conditionMessage(e))
  NULL
})
CLIM_FEED <- tryCatch(readRDS("data/annual_signals.rds"), error = function(e) {
  message("[climate] data/annual_signals.rds did not load, so no driver card is shown: ", conditionMessage(e))
  NULL
})
if (is.null(CLIM)) message("[climate] no driver card is shown: the climate layer did not load.")

# Site choices: rich labels, only sites that actually have data
site_tbl   <- D$sites_meta |> arrange(siteName)
SITE_CHO   <- setNames(site_tbl$site, paste0(site_tbl$site, " · ", site_tbl$siteName))
DEF_SITE   <- if ("SYCA" %in% site_tbl$site) "SYCA" else site_tbl$site[1]

site_present <- function(s) sort(unique(D$swc_long$analyte[D$swc_long$site == s]))
site_span    <- function(s) {
  r <- D$sites_meta[D$sites_meta$site == s, c("first","last")]
  if (!nrow(r) || is.na(r$first)) range(D$swc_long$collectDate) else c(r$first, r$last)
}
pick_default_analytes <- function(s) {
  p <- site_present(s)
  a <- if ("specificConductanceField" %in% p) "specificConductanceField" else p[1]
  b <- if ("ANC" %in% p) "ANC" else setdiff(p, a)[1]
  c(a, b)
}
DEF_A <- pick_default_analytes(DEF_SITE); DEF_SPAN <- site_span(DEF_SITE)
DEF_SITE_B <- (setdiff(site_tbl$site, DEF_SITE))[1]   # a different site for the two-site compare

## ---- Theme ---------------------------------------------------------------
aqua_theme <- bs_theme(
  version = 5,
  # Light "desert-day" base (the app DEFAULTS to light); the brand teal #0E7C9B is
  # kept as primary for chart/cover cohesion. The dark-mode system + the dark
  # value-box info-boxes are carried in the bs_add_rules() CSS below.
  bg = "#FBFDFE", fg = "#16243a",
  primary = "#0E7C9B", secondary = "#4A6575",   # darkened for >=4.5:1 contrast on white (.scope-note token)
  success = "#3f9a52", info = "#2f8fc4", warning = "#d6a31c", danger = "#e0685a",
  # Inter / Inter Tight are named as PLAIN CSS font-families here (bslib
  # font_collections of bare strings), NOT font_google(). font_google() defaults to
  # local = TRUE, which makes bslib DOWNLOAD the font from Google and compile it into
  # the theme AT APP STARTUP. On Connect Cloud that live fetch runs on every cold start
  # against an empty cache; when Google Fonts is slow/unreachable the Sass compile
  # blocks/fails during boot -> black screen / "start-up error" (republish only re-primes
  # the cache until the next recycle). Naming the family as a string does ZERO network at
  # boot; the real glyphs are delivered client-side by the non-blocking <link> in
  # tags$head below (display=swap), with a system-sans fallback. See
  # docs/neonize-playbook.md §4.
  base_font = bslib::font_collection(
    "Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = bslib::font_collection(
    "Inter Tight", "Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  "border-radius" = "0.6rem"
) |>
  bs_add_rules("
    .value-box { box-shadow: 0 1px 5px rgba(11,42,58,.08); }
    .card { box-shadow: 0 1px 5px rgba(11,42,58,.06); }
    .vb-door { cursor: pointer; transition: transform .12s ease; height:100%; }
    .vb-door > * { height:100%; }
    .vb-door:hover { transform: translateY(-2px); }
    .value-box .value-box-title { font-size:.8rem; opacity:.9; }
    .value-box .value-box-value { white-space: nowrap; }
    /* full opacity + a darker grey: >= 4.5:1 on the light page and the cards */
    .info-link { color: #3d5564; opacity:1; text-decoration:none; font-size:1rem;
                 display:inline-flex; align-items:center; padding:.15rem .3rem; line-height:1; }
    .info-link:hover { color: #0a5f78; }
    [data-bs-theme='dark'] .info-link { color: #b9d3e2; }
    [data-bs-theme='dark'] .info-link:hover { color: #6ee6f0; }
    /* 'Use full record' is a text link, keep it underlined so it reads as one */
    #full_range { text-decoration: underline; text-underline-offset: 2px; }
    @media (pointer:coarse) {
      .info-link { min-width:44px; min-height:44px; justify-content:center; }
      .leaflet-touch .leaflet-bar a { width:44px; height:44px; line-height:44px; }
    }
    /* visible keyboard focus everywhere a pointer user gets a hover state */
    #shiny-modal .btn:focus-visible { outline:3px solid #0E7C9B; outline-offset:2px; }
    .home-btn:focus-visible, .flagship-btn:focus-visible, .vb-door:focus-visible,
    .qc-pill:focus-visible, .cb-change:focus-visible, .cb-report:focus-visible,
    a:focus-visible, .info-link:focus-visible { outline:3px solid #0E7C9B; outline-offset:2px; }
    [data-bs-theme='dark'] #shiny-modal .btn:focus-visible,
    [data-bs-theme='dark'] .home-btn:focus-visible, [data-bs-theme='dark'] .flagship-btn:focus-visible,
    [data-bs-theme='dark'] .vb-door:focus-visible, [data-bs-theme='dark'] a:focus-visible,
    [data-bs-theme='dark'] .info-link:focus-visible { outline-color:#6ee6f0; }
    /* skip link: hidden until focused (Bootstrap's .visually-hidden-focusable) */
    .skip-link:focus { position:fixed !important; top:8px; left:8px; z-index:7000; background:#0a5f78;
                       color:#fff !important; padding:.5rem .9rem; border-radius:.4rem; font-weight:700; }
    /* top-bar suite link */
    .tb-suite { color:#0a5f78; font-weight:700; font-size:.86rem; text-decoration:none;
                min-height:44px; display:inline-flex; align-items:center; gap:.3rem; }
    .tb-suite:hover { text-decoration:underline; color:#0a5f78; }
    [data-bs-theme='dark'] .tb-suite { color:#6ee6f0; }
    /* partial-bundle banner (amber, persistent) */
    .partial-banner { background:#fff4d6; border:1px solid #d6a31c; color:#5c4300; border-radius:.5rem;
                      padding:.5rem .8rem; margin:0 0 .7rem; font-size:.88rem; font-weight:600; }
    [data-bs-theme='dark'] .partial-banner { background:#3a2c05; color:#ffe7a8; border-color:#c79a1c; }
    .data-through { text-align:center; color:var(--muted); font-size:12.5px; margin:-4px 0 12px; }
    [data-bs-theme='dark'] .data-through { color:#9fc2d6; }
    .context-band .cb-through { font-weight:500; opacity:1; font-size:.8rem; }
    .cb-note { display:inline-flex; align-items:center; gap:.25rem; font-size:.76rem; font-weight:700;
               background:rgba(14,124,155,.12); color:#0a5f78; border:1px solid rgba(14,124,155,.35);
               border-radius:1rem; padding:.05rem .55rem; text-decoration:none; position:relative; }
    .cb-note::before { content:''; position:absolute; left:0; right:0; top:50%; height:44px; transform:translateY(-50%); }
    .cb-note:hover { background:rgba(14,124,155,.22); color:#0a5f78; text-decoration:none; }
    [data-bs-theme='dark'] .cb-note { color:#6ee6f0; border-color:rgba(110,230,240,.4); background:rgba(52,198,216,.14); }
    /* page footer */
    .app-footer { max-width:1040px; margin:28px auto 12px; padding:14px 6px 4px; border-top:1px solid var(--line);
                  color:var(--muted); font-size:12.5px; line-height:1.55; }
    .app-footer p { margin:0 0 .35rem; }
    .app-footer a { color:#0a5f78; }
    [data-bs-theme='dark'] .app-footer { color:#9fc2d6; }
    [data-bs-theme='dark'] .app-footer a { color:#6ee6f0; }
    .app-footer .cite { font-size:11.5px; }
    .sibling-current { font-weight:700; border-style:dashed; }
    .sibling-current .sibling-here { font-weight:400; }
    /* phone: compact summary value boxes (two per row) */
    @media (max-width:560px) {
      #summary_strip .bslib-value-box { min-height:0 !important; height:auto !important; }
      #summary_strip .bslib-value-box .value-box-area { padding:.45rem .6rem !important; }
      #summary_strip .bslib-value-box .value-box-title { font-size:.7rem; margin-bottom:.1rem; }
      #summary_strip .bslib-value-box .value-box-value { font-size:1.15rem !important; white-space:normal;
                                                         overflow-wrap:anywhere; margin-bottom:.1rem; }
      #summary_strip .bslib-value-box p { font-size:.7rem; margin-bottom:0; }
      #summary_strip .bslib-value-box .value-box-showcase { max-height:34px; overflow:hidden; }
      #summary_strip .bslib-grid { gap:.5rem !important; }
    }
    .help-q { opacity:.55; cursor:pointer; font-size:.82em; vertical-align:middle; }
    .help-q:hover { opacity:1; }
    .value-box .help-q { color: currentColor; }
    .card-header { font-weight:600; }
    .scope-note { color: var(--bs-secondary); font-style: italic; font-size:.82rem; }
    /* this site's climate driver (Seasonal pattern tab): the rail is amber for a
       suggestive result, teal for a supported one, grey otherwise */
    .drv-body { border-left:4px solid #9aa4ad; padding:.1rem 0 .1rem .8rem; margin:.2rem 0; }
    .drv-body.drv-tier-suggestive { border-left-color:#C98A1E; }
    .drv-body.drv-tier-supported { border-left-color:#0E7C9B; }
    .drv-line { margin:0 0 .35rem; font-size:.92rem; line-height:1.45; }
    .drv-line:last-child { margin-bottom:0; }
    .drv-setting { font-weight:600; }
    .drv-caveat, .drv-pixel { color:var(--bs-secondary-color); }
    .drv-pixel { font-size:.85rem; }
    .drv-scope { font-size:.8rem; font-weight:600; padding:.15rem .6rem; border-radius:1rem;
                 background:rgba(14,124,155,.1); color:#0a5f78; }
    [data-bs-theme='dark'] .drv-scope { color:#6ee6f0; background:rgba(52,198,216,.14); }
    .drv-card .shiny-input-container { margin:0; width:auto; }
    .drv-card .shiny-input-radiogroup > .control-label { position:absolute; width:1px; height:1px; padding:0;
                                                         margin:-1px; overflow:hidden; clip:rect(0,0,0,0);
                                                         white-space:nowrap; border:0; }
    .drv-card .shiny-input-radiogroup .radio-inline { min-height:44px; display:inline-flex; align-items:center;
                                                      gap:.35rem; margin:0 .9rem 0 0; padding:0; cursor:pointer;
                                                      font-size:.85rem; font-weight:600; }
    .drv-card .shiny-input-radiogroup .radio-inline input { position:static; margin:0; }
    .drv-modal-note { font-size:.88rem; }
    .drv-list-head { margin-bottom:.2rem; }
    .drv-years { font-size:.86rem; margin:0 0 .8rem; padding-left:1.2rem; }
    .drv-table-wrap { overflow-x:auto; }
    .drv-table th, .drv-table td { font-size:.85rem; }
    .preset-reason { background: rgba(14,124,155,.06); border-left:3px solid var(--bs-primary);
                     padding:.5rem .75rem; border-radius:.3rem; font-size:.86rem; margin-bottom:.4rem; }

    /* --- interaction feedback (the front half of the loading loop) --- */
    /* every tappable control acknowledges the press instantly, before the server replies */
    .btn:active, .vb-door:active { transform: translateY(1px) scale(.985); filter: brightness(.96); }
    /* full-screen 'working' veil raised CLIENT-SIDE on heavy interactions (site/analyte/map…) */
    #wcOverlay { display:none; position:fixed; inset:0; z-index:6000; background:rgba(251,253,254,.84);
                 align-items:center; justify-content:center; flex-direction:column; gap:.7rem; }
    #wcOverlay .wc-spin { width:46px; height:46px; border:4px solid rgba(14,124,155,.2); border-top-color:#0E7C9B;
                          border-radius:50%; animation:wcspin .8s linear infinite; }
    /* mascot variant of the loader: drop the circle-border spinner, let the droplet bob */
    #wcOverlay .wc-spin.mascot-spin { border:none; border-radius:0; width:92px; height:auto; animation:none; }
    #wcOverlay .wc-msg { font-weight:600; color:#0E7C9B; letter-spacing:.2px; }
    @keyframes wcspin { to { transform:rotate(360deg); } }
    @media (prefers-reduced-motion: reduce) { #wcOverlay .wc-spin { animation:none; } }
    /* =====================================================================
       v2 FLOW chrome: the sidebar is gone. A slim TOP BAR (theme + How-it-
       works) sits above the summary strip; a sticky CONTEXT BAND below it
       carries the current site, a Change-site link (back to the picker map)
       and a Report download; and a SELECT PANEL on the Explore tab holds the
       relocated site/date/analyte controls beside the map.
       ===================================================================== */
    /* ---- top bar ---- */
    .top-bar { display:flex; align-items:center; justify-content:space-between;
               gap:12px; flex-wrap:wrap; padding:8px 4px 6px; margin:0 0 6px;
               border-bottom:1px solid var(--line); }
    .top-bar-brand { display:flex; align-items:center; gap:9px; min-width:0; }
    .top-bar-brand .tb-mark { font-size:20px; line-height:1; flex:none; color:var(--pine2); }
    .top-bar-brand .tb-mark .bi { color:var(--pine2); }
    .top-bar-brand .tb-title { font-weight:800; font-size:15px; color:var(--pine2);
                               letter-spacing:.2px; white-space:nowrap; }
    .top-bar-actions { display:flex; align-items:center; gap:12px; }
    .top-bar-actions .tb-help { min-height:44px; min-width:44px; display:inline-flex; align-items:center;
                                justify-content:center; font-weight:700; }
    .top-bar-actions .tb-help .tb-label { margin-left:.3rem; }
    .tb-theme { display:flex; align-items:center; gap:6px; }
    .tb-theme-lab { color:var(--muted); font-size:15px; display:inline-flex; align-items:center; }
    .tb-theme .form-check, .tb-theme bslib-input-dark-mode { min-height:44px; display:inline-flex; align-items:center; }
    [data-bs-theme='dark'] .top-bar-brand .tb-title,
    [data-bs-theme='dark'] .top-bar-brand .tb-mark,
    [data-bs-theme='dark'] .top-bar-brand .tb-mark .bi { color:var(--pine); }
    @media (max-width:560px) {
      .top-bar { padding:7px 2px; }
      .top-bar-brand .tb-title { font-size:13.5px; white-space:normal; }
      .top-bar-actions .tb-help .tb-label { display:none; } /* icon-only help on tiny screens */
      .top-bar-actions .tb-suite { white-space:nowrap; }
    }

    /* ---- context band (sticky 'what am I looking at + how do I switch') ---- */
    .context-band { position:sticky; top:0; z-index:20; background:#e7f1f5;
                    border:1px solid rgba(14,124,155,.16); border-radius:.5rem; padding:.4rem .75rem;
                    margin:.1rem 0 .7rem; font-size:.85rem; color:#0a5f78; font-weight:600;
                    display:flex; align-items:center; flex-wrap:wrap; gap:.35rem .9rem;
                    box-shadow:0 2px 6px rgba(0,0,0,.05); }
    .context-band .bi { color:#0E7C9B; flex:none; }
    .context-band .cb-site { display:inline-flex; align-items:center; gap:.35rem; }
    .context-band .cb-site-name { font-weight:800; }
    .context-band .cb-site-code { font-weight:600; opacity:.7; }
    .context-band .cb-armed { display:inline-flex; align-items:center; gap:.3rem; font-weight:600; opacity:.92; }
    .context-band .cb-actions { margin-left:auto; display:inline-flex; align-items:center; gap:.2rem; flex:none; }
    .cb-change, .cb-report { font-size:.86rem; font-weight:700; text-decoration:none;
                             color:#0E7C9B; padding:.3rem .55rem; border-radius:.4rem;
                             min-height:44px; display:inline-flex; align-items:center; gap:.25rem; }
    .cb-change:hover, .cb-report:hover { background:rgba(14,124,155,.12); color:#0a5f78; text-decoration:none; }
    .cb-report { border-left:1px solid rgba(14,124,155,.22); border-radius:0 .4rem .4rem 0; }
    [data-bs-theme='dark'] .context-band { background:#0c3350; border-color:rgba(52,198,216,.30); color:#6ee6f0; }
    [data-bs-theme='dark'] .context-band .bi { color:#34c6d8; }
    [data-bs-theme='dark'] .cb-change, [data-bs-theme='dark'] .cb-report { color:#6ee6f0; }
    [data-bs-theme='dark'] .cb-change:hover, [data-bs-theme='dark'] .cb-report:hover {
                            background:rgba(52,198,216,.16); color:#bdf2f7; }
    @media (max-width:560px) {
      /* sticky, the wrapped band covered a third of a phone screen: let it scroll away */
      .context-band { position:static; }
      /* the analyte names wrap to two lines on a phone: give the 18 rows room */
      #cor_lolli { height:720px !important; }
      .context-band .cb-armed { flex-basis:100%; order:3; }
      .context-band .cb-actions { margin-left:0; flex:1 1 100%; flex-wrap:wrap; row-gap:.3rem; }
      .context-band .cb-report { border-left:none; }   /* a wrapped Report kept a stray divider */
      .card-header .btn-group { flex-wrap:wrap; }
      /* page, tab card and chart card padding left a chart 259 of 375 px:
         tighten all three on a phone */
      body.bslib-page-fill { padding:.6rem; }
      #mainTabsWrap .tab-pane > .card-body { padding:.5rem; }
      #mainTabsWrap .tab-pane .bslib-card > .card-body { padding:.5rem; }
    }

    /* ---- relocated site-select panel (was the sidebar) ---- */
    .select-panel { max-width:980px; margin:6px auto 14px; text-align:left;
                    background:var(--bg); border:1px solid var(--line);
                    border-left:4px solid var(--pine2); border-radius:14px;
                    padding:16px 18px; box-shadow:0 4px 16px var(--shadow); }
    [data-bs-theme='dark'] .select-panel { background:linear-gradient(180deg,#0c3350 0%,var(--paper) 100%); }
    .select-panel .sp-head { font-weight:700; color:#0a5f78; font-size:13.5px;
                             display:flex; align-items:center; gap:7px; margin-bottom:12px; }
    [data-bs-theme='dark'] .select-panel .sp-head { color:var(--pine); }
    .select-panel .sp-row { display:flex; gap:16px; flex-wrap:wrap; align-items:flex-end; margin-bottom:4px; }
    .select-panel .sp-row-analytes { align-items:flex-end; }
    .select-panel .sp-field { flex:1 1 230px; min-width:190px; }
    .select-panel .sp-field-date { flex:1 1 250px; min-width:220px; }
    .select-panel .sp-field .form-group,
    .select-panel .sp-field .shiny-input-container { margin-bottom:0; width:100%; }
    .select-panel label, .select-panel .control-label { color:var(--ink); font-weight:600; font-size:13px; }
    .select-panel .sp-field .form-control,
    .select-panel .sp-field .form-select,
    .select-panel .sp-field .selectize-input,
    .tune-details .sp-field .selectize-input,
    .selectize-control .selectize-input { min-height:44px; }
    .select-panel .input-daterange { display:flex; gap:6px; }
    .select-panel .input-daterange .form-control { min-height:44px; }
    .select-panel .sp-date-sub { display:flex; align-items:center; flex-wrap:wrap; gap:.4rem .7rem; margin-top:.3rem; }
    .select-panel .sp-swap { flex:0 0 auto; padding-bottom:.35rem; }
    .select-panel .sp-swap .btn, .tune-details .sp-swap .btn { min-height:44px; }
    .select-panel .sp-row-preset { align-items:flex-end; }
    .select-panel .sp-preset-note { flex:1 1 220px; padding-bottom:.55rem; }
    .select-panel .sp-armed { margin-top:.6rem; display:flex; align-items:center; flex-wrap:wrap; gap:.35rem; }
    @media (max-width:640px) {
      .select-panel { padding:14px 13px; }
      .select-panel .sp-row { gap:10px; }
      .select-panel .sp-field, .select-panel .sp-field-date { flex:1 1 100%; min-width:0; }
      .select-panel .sp-swap { width:100%; text-align:center; }
      .select-panel .sp-swap .btn { width:100%; }
    }

    /* small clickable QC pill: a flagged extreme was excluded, click to audit */
    .qc-pill { margin-left:auto; flex:none; display:inline-flex; align-items:center; gap:.3rem;
               background:rgba(214,163,28,.16); color:#9a7314; border:1px solid rgba(214,163,28,.4);
               border-radius:1rem; padding:.05rem .55rem; font-size:.76rem; font-weight:600;
               cursor:pointer; text-decoration:none; line-height:1.5; }
    .qc-pill:hover { background:rgba(214,163,28,.28); color:#7a5a10; }
    /* the pill looks 22px tall; a transparent ::before gives it a 44px hit area */
    .qc-pill { position:relative; }
    .qc-pill::before { content:''; position:absolute; left:0; right:0; top:50%; height:44px; transform:translateY(-50%); }
    .qc-pill .bi { color:#b8860b !important; }
    [data-bs-theme='dark'] .qc-pill { background:rgba(110,230,196,.14); color:#6ee6c4;
               border-color:rgba(110,230,196,.4); }
    [data-bs-theme='dark'] .qc-pill .bi { color:#6ee6c4 !important; }

    /* (the value-box dark info-box treatment lives in the DESERT-NIGHT block
       below, replacing the old water-flow gradient) */

    /* =====================================================================
       DESERT-NIGHT design tokens. The app DEFAULTS to light (:root = desert-
       day), but the prominent INFO BOXES (the value boxes) wear the dark
       desert-night scheme in BOTH modes (the
       'light page, dark hero' cascade look). Toggling dark swaps the tokens.
       ===================================================================== */
    :root {
      --pine: #1a9fb0; --pine2: #0e7c9b; --terra: #2f8fc4; --cardinal: #4aa3e0;
      --gold: #c79a1c; --gold-ink: #9a7314; --sky: #2f8fc4; --green: #3f9aa0;
      --ink: #122636; --muted: #5a6a82; --bg: #eef5fb; --paper: #ffffff;
      --line: #d6e0ee; --shadow: rgba(52,198,216,.10);
    }
    [data-bs-theme='dark'] {
      --pine: #34c6d8; --pine2: #6ee6f0; --terra: #4aa3e0; --cardinal: #4aa3e0;
      --gold: #6ee6c4; --gold-ink: #6ee6c4; --sky: #4aa3e0; --green: #6ee6c4;
      --ink: #e6f4fb; --muted: #9fc2d6; --bg: #04111e; --paper: #0c3350;
      --line: rgba(255,255,255,.12); --shadow: rgba(0,0,0,.5);
    }
    /* body aurora gradients (aqua/blue), both modes */
    body {
      background:
        radial-gradient(1100px 520px at 8% -8%, rgba(52,198,216,.05), transparent 60%),
        radial-gradient(900px 460px at 102% 2%, rgba(74,163,224,.04), transparent 55%),
        linear-gradient(180deg, #eef5fb 0%, #e6eef8 100%);
      background-attachment: fixed;
    }
    [data-bs-theme='dark'] body {
      background:
        radial-gradient(1100px 520px at 8% -8%, rgba(52,198,216,.12), transparent 60%),
        radial-gradient(900px 460px at 102% 2%, rgba(74,163,224,.10), transparent 55%),
        radial-gradient(900px 600px at 50% 120%, rgba(110,230,196,.06), transparent 60%),
        linear-gradient(180deg, #04111e 0%, #020a13 100%);
    }

    /* the value-box sheen sweep; reduced-motion gated at the bottom */
    @keyframes wcSheen { 0% { left:-65%; opacity:0; } 12% { opacity:.85; } 100% { left:135%; opacity:0; } }

    /* ---- DARK 'info-box' value boxes on the LIGHT page (the cascade look) ---- *
     * bslib value_box() renders as .value-box with a bg-{theme} utility. We
     * override ALL of them to the dark navy-glass command scheme with light text
     * + a per-theme accent rail, in BOTH modes, then add a sheen-sweep + lift. */
    .value-box, .bslib-value-box {
      position: relative; overflow: hidden; isolation: isolate;
      background: linear-gradient(180deg, #0c3350 0%, #04111e 100%) !important;
      border: 1px solid rgba(255,255,255,.10) !important;
      border-top: 3px solid var(--vb-accent, #34c6d8) !important;
      box-shadow: 0 12px 28px -12px rgba(3,8,20,.6) !important;
      transition: transform .2s cubic-bezier(.22,1,.36,1), box-shadow .28s ease;
    }
    /* per-theme accent rail, mapped from bslib's bg-{theme} class on the box */
    .value-box.bg-primary,   .bslib-value-box.bg-primary,   .bslib-value-box.text-bg-primary   { --vb-accent: #34c6d8; }
    .value-box.bg-secondary, .bslib-value-box.bg-secondary, .bslib-value-box.text-bg-secondary { --vb-accent: #9fc2d6; }
    .value-box.bg-success,   .bslib-value-box.bg-success,   .bslib-value-box.text-bg-success   { --vb-accent: #6ee6c4; }
    .value-box.bg-warning,   .bslib-value-box.bg-warning,   .bslib-value-box.text-bg-warning   { --vb-accent: #6ee6f0; }
    .value-box.bg-info,      .bslib-value-box.bg-info,      .bslib-value-box.text-bg-info      { --vb-accent: #4aa3e0; }
    .value-box.bg-danger,    .bslib-value-box.bg-danger,    .bslib-value-box.text-bg-danger    { --vb-accent: #fb8a7e; }
    .value-box.bg-dark,      .bslib-value-box.bg-dark,      .bslib-value-box.text-bg-dark      { --vb-accent: #6ee6f0; }
    /* force light text inside every value box (bslib's text-bg-* utilities vary) */
    .value-box, .value-box *, .bslib-value-box, .bslib-value-box * { color: #ffffff !important; }
    .value-box .value-box-title, .bslib-value-box .value-box-title { color: #9fc2d6 !important; font-weight: 600; }
    .value-box .value-box-value, .bslib-value-box .value-box-value { color: #ffffff !important; }
    .value-box .help-q, .bslib-value-box .help-q { color: #9fc2d6 !important; }
    .value-box::after {              /* keep the soft top sheen */
      content:''; position:absolute; inset:0; pointer-events:none; z-index:0;
      background: radial-gradient(130% 90% at 12% -10%, rgba(255,255,255,.10), transparent 55%); }
    .value-box > * { position: relative; z-index: 1; }
    /* sheen-sweep on hover for the clickable value-box 'doors' */
    .vb-door .value-box::before {
      content:''; position:absolute; top:0; left:-65%; width:55%; height:100%; z-index:2;
      background: linear-gradient(100deg, transparent, rgba(255,255,255,.45), transparent);
      transform: skewX(-18deg); pointer-events:none; opacity:0; }
    .vb-door:hover .value-box::before { animation: wcSheen .85s ease; }
    .value-box:hover {
      box-shadow: 0 18px 36px rgba(0,0,0,.5), 0 0 0 1px rgba(52,198,216,.32) !important; }

    @media (prefers-reduced-motion: reduce) {
      .vb-door .value-box::before { animation: none !important; }
      .value-box:hover, .vb-door:hover { transform: none; }
    }

    /* ============ in-app mascot: loader · splash guide ============ */
    .mascot { display:block; width:100%; height:auto; overflow:visible; }
    .mascot-ear-l, .mascot-ear-r { transform-box:fill-box; transform-origin:50% 88%; }
    .mascot-eyes { transform-box:fill-box; transform-origin:center; }
    @keyframes mascotBob { 0%,100% { transform: translateY(0); } 50% { transform: translateY(-5px); } }
    @keyframes mascotEarL { 0%,100% { transform: rotate(0); } 50% { transform: rotate(-9deg); } }
    @keyframes mascotEarR { 0%,100% { transform: rotate(0); } 50% { transform: rotate(9deg); } }
    @keyframes mascotBlink { 0%,92%,100% { transform: scaleY(1); } 96% { transform: scaleY(.1); } }
    /* loader: the droplet bobs + blinks while data loads */
    .mascot-spin .mascot { animation: mascotBob 1.5s ease-in-out infinite; }
    .mascot-spin .mascot-ear-l { animation: mascotEarL 1.5s ease-in-out infinite; }
    .mascot-spin .mascot-ear-r { animation: mascotEarR 1.5s ease-in-out infinite; }
    .mascot-spin .mascot-eyes { animation: mascotBlink 3.4s ease-in-out infinite; }
    /* splash guide: a friendly nudge in the corner while no site is loaded */
    .splash-guide { position:fixed; right:18px; bottom:16px; z-index:30; display:flex; align-items:flex-end; gap:6px; pointer-events:none; }
    .splash-guide .sg-mascot { width:74px; flex:none; }
    .splash-guide .sg-mascot .mascot { animation: mascotBob 2.6s ease-in-out infinite; }
    .splash-guide .sg-mascot .mascot-ear-l { animation: mascotEarL 2.6s ease-in-out infinite; }
    .splash-guide .sg-mascot .mascot-ear-r { animation: mascotEarR 2.6s ease-in-out infinite; }
    .splash-guide .sg-mascot .mascot-eyes { animation: mascotBlink 4.2s ease-in-out infinite; }
    .splash-guide .sg-bubble { margin-bottom:34px; background:var(--paper); border:1px solid var(--line); color:#0a5f78;
      font-size:12.5px; font-weight:700; padding:6px 11px; border-radius:12px 12px 2px 12px;
      box-shadow:0 8px 20px -8px var(--shadow); white-space:nowrap; }
    [data-bs-theme='dark'] .splash-guide .sg-bubble { color:#6ee6f0; }
    .splash-guide.wave .sg-mascot { transform-box:fill-box; transform-origin:50% 90%; animation: mascotWave 1s ease 3; }
    @keyframes mascotWave { 0%,100% { transform: rotate(0); } 25% { transform: rotate(-10deg); } 75% { transform: rotate(10deg); } }
    @media (max-width:640px) { .splash-guide { display:none; } }
    @media (prefers-reduced-motion: reduce) {
      .mascot-spin .mascot, .mascot-spin .mascot-ear-l, .mascot-spin .mascot-ear-r, .mascot-spin .mascot-eyes,
      .splash-guide .sg-mascot .mascot, .splash-guide .sg-mascot .mascot-ear-l, .splash-guide .sg-mascot .mascot-ear-r,
      .splash-guide .sg-mascot .mascot-eyes, .splash-guide.wave .sg-mascot { animation:none !important; }
    }

    /* ====================================================================== *
     *  'Browse all sites': a CLOSED-by-default collapsible site list          *
     *  under the Explore map. Matches the canonical sibling pattern (Small    *
     *  Mammal .picker-list / Birds .site-browse) but wears THIS app's aqua    *
     *  accent (--pine2 #0E7C9B / --pine #1a9fb0 from the desert-night tokens).*
     * ====================================================================== */
    .site-browse { margin: 12px 0 2px; text-align: left; }
    /* kill the native disclosure triangle */
    .site-browse > summary { list-style: none; }
    .site-browse > summary::-webkit-details-marker { display: none; }
    .site-browse > summary:focus-visible { outline: none; }
    .site-browse-summary {
      display: flex; align-items: center; gap: .55rem; min-height: 40px;
      padding: .5rem .85rem; cursor: pointer; user-select: none;
      background: var(--paper); border: 1px solid var(--line); border-radius: .6rem;
      color: var(--pine2); font-weight: 600; font-size: .92rem;
      box-shadow: 0 1px 4px var(--shadow); transition: background .15s ease, border-color .15s ease;
    }
    .site-browse-summary:hover { background: var(--bg); border-color: var(--pine); }
    .site-browse > summary:focus-visible .site-browse-summary {
      border-color: var(--pine); box-shadow: 0 0 0 3px rgba(14,124,155,.25); }
    .site-browse-summary .bi { color: var(--pine2); }
    .sb-chevron { display: inline-flex; margin-left: auto; color: var(--pine);
      opacity: .85; transition: transform .2s ease; }
    .site-browse[open] .sb-chevron { transform: rotate(180deg); }
    .site-browse-grid {
      margin-top: 8px; max-height: 340px; overflow-y: auto;
      display: grid; grid-template-columns: repeat(3, 1fr); gap: 4px 10px;
      padding: 8px; border: 1px solid var(--line); border-radius: .6rem;
      background: var(--paper);
    }
    .site-browse-link {
      display: block; padding: 6px 9px; border-radius: 8px; min-height: 44px;
      color: var(--ink); font-size: 13px; text-decoration: none; }
    .site-browse-link:hover { background: var(--bg); color: var(--pine2); }
    .site-browse-link b { color: var(--pine2); }
    .sb-meta { color: var(--muted); font-size: 11.5px; }
    @media (max-width: 900px) { .site-browse-grid { grid-template-columns: repeat(2, 1fr); } }
    @media (max-width: 560px) { .site-browse-grid { grid-template-columns: 1fr; } }

    /* ====================================================================== *
     *  Leaflet picker map + site-choice popup. The popup card carries the     *
     *  same two-choice pattern (Explore | About) as the sibling apps, bound   *
     *  directly into each marker so a tap opens it client-side.               *
     * ====================================================================== */
    #map.leaflet-container { border-radius: 10px; background: var(--paper); font: inherit; }
    .wc-pop-card .leaflet-popup-content-wrapper { border-radius: 14px; box-shadow: 0 12px 36px rgba(12,35,75,.24); }
    .wc-pop-card .leaflet-popup-content { margin: 12px 14px; }
    /* a leaflet popup keeps its own surface (outside the bslib card), so theme it explicitly */
    .wc-pop-card .leaflet-popup-content-wrapper,
    .wc-pop-card .leaflet-popup-tip { background: #ffffff; color: #0a2230; }
    [data-bs-theme='dark'] .wc-pop-card .leaflet-popup-content-wrapper,
    [data-bs-theme='dark'] .wc-pop-card .leaflet-popup-tip { background: #10203f; color: #e8eef6; }
    .wc-pop-t { font-weight: 700; font-size: .98rem; line-height: 1.2; }
    .wc-pop-code { font-weight: 500; opacity: .65; }
    .wc-pop-s { font-size: .78rem; opacity: .8; margin: 2px 0 4px; }
    .wc-pop-v { font-size: .86rem; margin: 4px 0; }
    .wc-pop-v.wc-pop-na { font-style: italic; opacity: .7; }
    .wc-pop-sub { font-weight: 400; opacity: .7; }
    .wc-pop-n { font-size: .78rem; opacity: .85; margin-bottom: 9px; }
    .wc-pop-actions { display: flex; gap: 6px; flex-wrap: wrap; }
    .wc-pop-btn { border: 0; border-radius: 8px; padding: 7px 11px; font-size: .82rem; font-weight: 600;
                  cursor: pointer; transition: background .15s ease; }
    .wc-pop-go { background: #0E7C9B; color: #fff; }
    .wc-pop-go:hover { background: #0b6580; }
    .wc-pop-info { background: rgba(14,124,155,.12); color: #0E7C9B; }
    .wc-pop-info:hover { background: rgba(14,124,155,.2); }
    [data-bs-theme='dark'] .wc-pop-info { background: rgba(70,198,218,.16); color: #7fd6e6; }
    .leaflet-control.legend { border-radius: 10px; font-size: 11px; pointer-events: none; }
    /* an open marker popup owns the map: hide the legend so it never covers Explore/About */
    .leaflet-container:has(.leaflet-popup) .info.legend { display: none; }
    @media (max-width: 700px) {
      .leaflet-control.legend.info { font-size: 10px; padding: 4px 6px; }
      .info.legend i { width: 12px; height: 12px; }
    }

    /* ====================================================================== *
     *  PAGE MUST SCROLL. page_fillable clamps the page to 100vh with          *
     *  overflow-y:hidden; this dashboard is taller than the viewport by       *
     *  design, so on a normal-height screen the picker map (it sits ~960px    *
     *  down) and everything below the fold were CLIPPED and unreachable (no   *
     *  page scroll). Let the fill page grow to its content height and scroll. *
     * ====================================================================== */
    html { height: auto !important; }
    .bslib-page-fill { height: auto !important; min-height: 100vh; overflow-y: auto !important; }

    /* closed-by-default 'Show all analytes' wrapper for the full correlation DT */
    .cor-table-details { margin: 6px 0 2px; }
    .cor-table-details > summary { list-style: none; }
    .cor-table-details > summary::-webkit-details-marker { display: none; }
    .cor-table-details[open] .sb-chevron { transform: rotate(180deg); }

    /* in-app sibling links (About modal) */
    .sibling-chip { display: inline-flex; align-items: center; padding: .2rem .6rem;
      border: 1px solid var(--line); border-radius: 1rem; font-size: .82rem;
      color: var(--pine2); text-decoration: none; background: var(--paper); }
    .sibling-chip:hover { background: var(--bg); border-color: var(--pine); color: var(--pine2); }

    /* ====================================================================== *
     *  MAP-FIRST SPLASH (sibling pattern: My Little Inverts / Small Mammal).  *
     *  #splash is visible at startup; entering a site hides it + shows        *
     *  #mainTabsWrap. The hero carries the title + flagship button; the map   *
     *  is the hero element; a .select-panel under it is the by-name path.     *
     * ====================================================================== */
    #splash { max-width: 1040px; margin: 0 auto; }
    .app-hero-splash { text-align: center; margin: 8px auto 14px; max-width: 880px; }
    .app-title { font-family: 'Inter Tight', Inter, sans-serif; font-weight: 800;
      font-size: 30px; color: var(--pine2); letter-spacing: .2px; margin: 0 0 6px;
      display: inline-flex; align-items: baseline; gap: 10px; flex-wrap: wrap; justify-content: center; }
    [data-bs-theme='dark'] .app-title { color: var(--pine); }
    .title-tag { font-size: 12px; font-weight: 700; text-transform: uppercase; letter-spacing: .8px;
      color: var(--gold-ink); background: rgba(199,154,28,.14); border: 1px solid rgba(199,154,28,.35);
      border-radius: 1rem; padding: 2px 9px; line-height: 1.4; }
    [data-bs-theme='dark'] .title-tag { color: var(--gold); background: rgba(110,230,196,.12); border-color: rgba(110,230,196,.35); }
    .app-subtitle { color: var(--muted); font-size: 15px; line-height: 1.5; margin: 0 auto; max-width: 760px; }
    .splash-orient { text-align: center; color: var(--ink); font-size: 14.5px; line-height: 1.5;
      margin: 0 auto 12px; max-width: 760px; }
    .splash-orient b { color: var(--pine2); }
    [data-bs-theme='dark'] .splash-orient b { color: var(--pine); }
    /* the flagship 'best 3 seconds' button, the visual primary above the map */
    .flagship-wrap { max-width: 760px; margin: 0 auto 14px; }
    .flagship-btn { width: 100%; min-height: 56px; background: #0E7C9B !important; border-color: #0E7C9B !important;
      color: #fff !important; font-weight: 700; font-size: 16px; border-radius: 12px;
      box-shadow: 0 8px 22px -8px rgba(14,124,155,.6); display: inline-flex; align-items: center;
      justify-content: center; gap: 8px; text-align: center; line-height: 1.35; }
    .flagship-btn:hover { background: #0b6580 !important; border-color: #0b6580 !important;
      transform: translateY(-2px); box-shadow: 0 14px 30px -10px rgba(14,124,155,.7); }
    .flagship-btn .bi { color: #fff !important; }
    .flagship-btn .fb-text { display: inline-flex; flex-direction: column; align-items: center; line-height: 1.2; }
    .flagship-btn .fb-main { font-weight: 700; font-size: 16px; }
    .flagship-btn .fb-sub { font-weight: 500; font-size: 12.5px; opacity: 1; margin-top: 1px; }
    .splash-colour-by { max-width: 760px; margin: 0 auto 6px; text-align: left; }
    .splash-colour-by label, .splash-colour-by .control-label { color: var(--ink); font-weight: 600; font-size: 13.5px; }
    .splash-map-wrap { margin: 0 auto 8px; }
    .splash-map-hint { text-align: center; color: var(--muted); font-size: 12.5px; margin: 4px 0 10px; }
    .splash-map-hint .bi { color: var(--pine); }
    /* phone: shorten the splash map so the picker dots clear the fold */
    @media (max-width: 700px) { #map { height: 380px !important; } }
    /* collapsed 'Fine-tune the comparison' details (reuse the .site-browse chrome) */
    .tune-details { max-width: 980px; margin: 8px auto 4px; }
    .tune-details > summary { list-style: none; }
    .tune-details > summary::-webkit-details-marker { display: none; }
    .tune-details[open] .sb-chevron { transform: rotate(180deg); }
    .tune-body { margin-top: 8px; padding: 14px 16px; border: 1px solid var(--line);
      border-radius: .6rem; background: var(--paper); }
    @media (max-width: 640px) { .app-title { font-size: 24px; } .flagship-btn .fb-main { font-size: 15px; } .flagship-btn .fb-sub { font-size: 11px; } }

    /* ---- home-nav quick-jump grid (Overview tab; ported from the siblings) ---- */
    .home-nav { display: grid; grid-template-columns: repeat(5, 1fr); gap: 12px; margin: 6px 2px 18px; }
    @media (max-width: 1100px) { .home-nav { grid-template-columns: repeat(3, 1fr); } }
    @media (max-width: 620px)  { .home-nav { grid-template-columns: repeat(2, 1fr); } }
    @media (max-width: 400px)  { .home-nav { grid-template-columns: 1fr; } }
    .home-btn { display: flex; flex-direction: column; align-items: flex-start; gap: 2px; text-align: left;
      background: var(--pine2); border: 1px solid var(--pine2); border-top: 4px solid var(--gold);
      border-radius: 10px; padding: 14px 15px; box-shadow: 0 4px 12px -4px var(--shadow);
      transition: transform .15s, box-shadow .15s, background .15s; height: 100%; }
    .home-btn:hover { transform: translateY(-3px); box-shadow: 0 14px 26px -10px rgba(12,35,75,.5); background: var(--pine); }
    .home-btn, .home-btn > div, .home-btn span { color: #fff !important; }
    .home-btn .bi { font-size: 22px; color: #ffe7a8 !important; margin-bottom: 4px; }
    [data-bs-theme='dark'] .home-btn .bi { color: var(--gold) !important; }
    .home-btn > div { font-weight: 800; font-size: 15px; }
    .home-btn small { color: #cfe3ee !important; font-size: 11.5px; font-weight: 400; line-height: 1.3; }
    .home-btn:active { transform: translateY(0) scale(.99); }
    /* the signature 'star' door (Compare/Relationship) gets the gold-accent emphasis */
    .home-btn-star { border-top-color: var(--gold); box-shadow: 0 8px 18px -8px var(--gold-ink); }
    @media (prefers-reduced-motion: reduce) { .home-btn:hover, .flagship-btn:hover { transform: none; } }
  ")

## ---- Per-tab info-modal content (progressive disclosure) -----------------
INFO <- list(
  compare = list("How the time series works", HTML(
    "Both analytes are matched on collection date and drawn on a shared time axis. <b>Normalized</b>
     mode standardizes each series to mean 0, SD 1 so you compare <i>shape</i> even when the
     units differ. <b>Dual axis (raw)</b> shows the original values on two independent scales,
     but two lines close together on independent axes do <i>not</i> by themselves imply correlation
     (use the Relationship tab to test that). Open markers are samples below the detection limit that
     carry a reported value. Ticks along the bottom are below-detection samples NEON reported without a
     value; they count in every n and are never drawn as a value. A dashed line marks a method,
     detection-limit or site change (the July 2019 nutrient method change, the November 2023 iron,
     manganese and TSS change, the January 2022 Sycamore Creek reach move), and a light band marks a
     sampling gap or NEON's bromide, chloride and fluoride high-reading window; hover a label for NEON's
     note. No line is drawn across a gap. <b>How this site was sampled</b>, under each chart, lists
     every note with its source.
     Source: NEON DP1.20093.001 (external lab and field probe).")),
  relationship = list("How the regression works", HTML(
    "An ordinary least-squares line fit to date-paired samples. <b>R²</b> is the share of variance in the
     secondary analyte explained by the main one; the <b>p-value</b> tests whether the slope differs from
     zero; the shaded band is the 95% confidence interval. These are repeated measures through time, not
     independent observations, so temporal autocorrelation makes the p-value optimistic (a lag-1
     autocorrelation flag is shown). Correlation is not causation: both analytes may track a third driver
     such as discharge or season.")),
  correlations = list("How the correlation screen works", HTML(
    "Each coefficient is computed only on dates where both analytes were sampled (n shown per row).
     <b>Spearman ρ</b> is the headline because water-chemistry data are typically skewed and relationships
     are often monotonic-but-nonlinear; Pearson r (linear) is shown alongside. This screens ~34 analytes
     at once, so some low p-values will appear by chance (multiple comparisons); treat results as
     hypothesis-generating, never confirmatory. Rows with fewer than 8 paired samples are flagged
     unreliable and greyed. The bracket after ρ is a 95% interval (Fisher z, Bonett-Wright standard
     error). When both series are autocorrelated in the same direction, it uses the effective sample
     size n × (1 − r<sub>x</sub>r<sub>y</sub>) / (1 + r<sub>x</sub>r<sub>y</sub>), with r<sub>x</sub>
     and r<sub>y</sub> the lag-1 autocorrelations. The field and lab measurement of the same quantity
     (specific conductance, dissolved oxygen) is left out of the screen. A pair whose paired samples fall
     on both sides of a method, detection-limit or site change is also greyed and named: a step in both
     series at the change makes a correlation of its own (at Walker Branch, nitrite and ammonium give
     ρ 0.57 across the July 2019 method change, 0.00 before it and 0.09 after).")),
  seasonal = list("How the seasonal view works", HTML(
    "The main analyte is aggregated to monthly means of the measured series, then split by STL
     (Seasonal-Trend decomposition using Loess) into a smooth <b>trend</b>, a repeating <b>seasonal</b>
     cycle, and a <b>remainder</b>. Requires ≥ 24 months across ≥ 2 years. NEON grab samples are roughly
     monthly with gaps, so <b>interior months with no sample are linearly interpolated before decomposing</b>
     (the count is stamped on the chart); long gaps appear as smooth ramps and can understate real
     variability. This is descriptive of the record, not a calibrated forecast.")),
  predictor = list("How the predictor works", HTML(
    "A generalized linear model (<code>glm</code>) trained on this site's bundled records, estimating the
     main analyte from its three most-correlated analytes. Validated with repeated k-fold cross-validation;
     RMSE (root-mean-square error, in the analyte's units) is the typical out-of-sample miss, shown next
     to a mean-only baseline so you can judge whether the model adds anything. Because the 3 predictors are
     chosen on the full record, the cross-validated RMSE is mildly <b>optimistic</b>; treat it as a floor
     on the true error. Move the sliders within each predictor's observed range for a live estimate. This
     is an interpolation aid, not a calibrated sensor.")),
  data = list("About this table", HTML(
    "The wide table underlying every tab: one row per collection date for the selected site and range,
     one column per analyte. Units come from NEON; blank cells mean that analyte was not measured on that
     date. Use the buttons to download exactly the current site and range."))
)

# the info dot names what it explains (INFO[[key]][[1]], e.g. "How the time
# series works") so a screen reader hears more than "link"
info_link <- function(id) {
  k <- sub("^info_", "", id)
  lab <- if (!is.null(INFO[[k]])) INFO[[k]][[1]] else "How this is computed"
  actionLink(id, bs_icon("info-circle"), class = "info-link", title = lab, `aria-label` = lab)
}

## ---- Plain-language glossary + a (?) popover helper for jargon ------------
GLOSSARY <- list(
  spearman = HTML("<b>Spearman's rho (ρ)</b> measures whether two analytes <b>rise and fall together</b>,
    even if not in a straight line. <b>+1</b> = move together perfectly, <b>0</b> = no relationship,
    <b>−1</b> = one goes up as the other goes down. We default to it (over Pearson) because water-chemistry
    values are usually skewed."),
  pearson  = HTML("<b>Pearson's r</b> measures how close two analytes are to a <b>straight-line</b>
    relationship, on the same −1 to +1 scale as Spearman, but it assumes the link is linear."),
  n        = HTML("<b>n</b> is the number of dates where <b>both</b> analytes were measured, the sample
    size behind the number. Bigger n = more trustworthy."),
  r2       = HTML("<b>R²</b> is the share of one analyte's variation explained by the other (0–100%).
    Higher = the line fits the points better."),
  pval     = HTML("<b>p-value</b> is roughly the chance you'd see a relationship this strong if there were
    really none. Small (e.g. &lt; 0.05) suggests it isn't a fluke, though it's optimistic for samples
    repeated through time."),
  rmse     = HTML("<b>RMSE</b> is the model's typical miss, in the analyte's units. <b>Skill</b> compares it
    to simply guessing the average: <b>+50%</b> means the model's error is half that naive baseline (and a
    negative skill means it's worse than guessing the average)."),
  stl      = HTML("<b>STL</b> splits the monthly series into a slow <b>trend</b>, a repeating <b>seasonal</b>
    cycle, and leftover noise, computed from the measured monthly data."),
  censor   = HTML("<b>Below detection (BDL)</b> means the lab could not measure the analyte above its
    detection limit. Where NEON reports a number we keep it (drawn as an <b>open marker</b>) and never
    substitute a zero. Since spring 2022 NEON reports many non-detects with a blank concentration (change
    log 63904); those count in every n, show as ticks along the bottom of the time charts, and enter no fit.
    <b>Partly below detection</b> means some replicates of a sample were below the limit; the value is the
    mean of the detected replicates. In July 2019 NEON's lab changed methods for several nutrients and
    lowered their detection limits (change log 37505), so a long record can mix two detection regimes; a
    dashed line marks the change, and a correlation across it is greyed. When a large share of samples are below detection, a correlation is
    dominated by detection-limit <b>ties</b>, not chemistry, so we <b>grey out</b> any pair whose matched
    samples here are 25% or more below detection and treat it as <b>exploratory only</b> (Helsel 2012,
    <i>Statistics for Censored Environmental Data</i>).")
)
# small (?) icon that pops a plain-language explanation on click/hover
# (the trigger is a focusable span named after what it explains)
help_pop <- function(key, ttl = NULL)
  popover(tags$span(role = "button", tabindex = "0",
                    `aria-label` = paste0("Explain: ", ttl %||% key),
                    bs_icon("question-circle", class = "help-q")),
          GLOSSARY[[key]], title = ttl, placement = "top")

## ---- JS: onboarding localStorage + phone width ---------------------------
APP_JS <- HTML("
$(document).on('shiny:connected', function(){
  try { Shiny.setInputValue('welcome_seen', localStorage.getItem('neon_seen'), {priority:'event'}); }
  catch(e){ Shiny.setInputValue('welcome_seen', null, {priority:'event'}); }
  /* restore-last-session: hand the server the saved view-state string (or '') so
     the one-shot startup resolver can decide whether to auto-enter it. Same
     localStorage round-trip pattern as welcome_seen above. */
  try { Shiny.setInputValue('wc_restore', localStorage.getItem('wc_last') || '', {priority:'event'}); }
  catch(e){ Shiny.setInputValue('wc_restore', '', {priority:'event'}); }
  Shiny.setInputValue('client_w', window.innerWidth, {priority:'event'});
});
Shiny.addCustomMessageHandler('neon_set_seen', function(x){ try{ localStorage.setItem('neon_seen','1'); }catch(e){} });
/* persist the loaded view's state; the server pushes a {site,main,sec,d1,d2}
   object on every change while a site is loaded, never while on the splash. */
Shiny.addCustomMessageHandler('wc_save_state', function(msg){ try{ localStorage.setItem('wc_last', JSON.stringify(msg)); }catch(e){} });

/* ---- kickMaps: re-measure the leaflet site map after 'Change site' --------
   'Change site' re-shows the picker splash; the leaflet map may have been
   measured while #splash was hidden (0px wide), so dispatch a window 'resize'
   across several frames. A 'resize' makes every Leaflet map invalidateSize and
   re-fit the settled width instead of painting half-width / grey tiles. Mirrors
   the flagship Small Mammal kickMaps handler. */
/* close any open marker popup first (autoPan on a hidden map can loop), and
   only dispatch the resize once #map has a width: a resize while it is still
   0px wide measures nothing, so retry on the next frames instead. */
function wcCloseMapPopup(){
  try { var w = HTMLWidgets.find('#map'); if (w && w.getMap) w.getMap().closePopup(); } catch(e){}
}
Shiny.addCustomMessageHandler('kickMaps', function(msg){
  wcCloseMapPopup();
  var kick = function(tries){
    var m = document.getElementById('map');
    if (!m || m.clientWidth > 0) {
      /* the widget's own resize() applies a render the leaflet binding kept as
         pendingRenderData while the splash was hidden, then re-measures */
      try { var w = window.HTMLWidgets && HTMLWidgets.find('#map');
            if (m && w && typeof w.resize === 'function') w.resize(m.offsetWidth, m.offsetHeight); } catch(e){}
      try { window.dispatchEvent(new Event('resize')); } catch(e){}
      return;
    }
    if (tries < 30 && window.requestAnimationFrame) requestAnimationFrame(function(){ kick(tries + 1); });
  };
  if (window.requestAnimationFrame) requestAnimationFrame(function(){ kick(0); });
  [80, 250, 500, 900].forEach(function(t){ setTimeout(function(){ kick(25); }, t); });
});

/* ---- client-side 'working' veil ----------------------------------------
   A site/analyte/date/map change kicks off recompute on the worker; the
   per-output withSpinner can't paint until that work starts, so raise a veil
   on the GESTURE and clear it when Shiny goes idle (work finished). */
var wcSafety=null;
function wcVeilOn(){ var o=document.getElementById('wcOverlay'); if(!o) return;
  o.style.display='flex';
  if(navigator.vibrate){ try{ navigator.vibrate(12); }catch(e){} }
  clearTimeout(wcSafety); wcSafety=setTimeout(wcVeilOff, 30000); }   /* never stick */
function wcVeilOff(){ wcHold=null; var o=document.getElementById('wcOverlay'); if(o) o.style.display='none'; clearTimeout(wcSafety); }
/* A site load (enter_site) holds the veil past shiny:idle, because Shiny reports
   idle just before each flush and the idle alone said ready before the switch to
   the landing tab arrived. The hold ends when (1) the server says the flush with
   that switch has gone (wcVeilFlushed), (2) the context band names the site, and
   (3) the server answers a ping sent after both, so the work the same load set off
   has been flushed too (wcVeilPong). Then the veil clears and focus goes to the
   band. There is no timer beyond the 30 s safety above. */
var wcHold=null, wcPingSeq=0;
function wcVeilHold(site){ wcHold={site:site, flushed:false, ping:0}; wcVeilOn(); }
function wcVeilFlushed(site){ if(wcHold && wcHold.site===site){ wcHold.flushed=true; wcVeilSettle(); } }
function wcBandNames(site){ var c=document.querySelector('#context_band .cb-site-code');
  return !!c && (c.textContent||'').indexOf('('+site+')')>=0; }
function wcVeilSettle(){
  if(!wcHold || !wcHold.flushed || wcHold.ping || !wcBandNames(wcHold.site)) return;
  wcHold.ping=++wcPingSeq;
  try{ Shiny.setInputValue('wc_ready_ping', wcHold.ping, {priority:'event'}); }catch(e){ wcVeilOff(); }
}
function wcVeilPong(n){ if(!wcHold || wcHold.ping!==n) return; wcVeilOff(); wcFocusBand(); }
/* After a site load, keyboard focus goes to the context band (the site's name and
   record), as the hero band takes it in the other suite apps; a person already on
   a visible control outside the splash keeps their focus. The band's own div takes
   it: the output container around it has display: contents and cannot. */
function wcFocusBand(){
  var b=document.querySelector('#context_band .context-band'); if(!b) return;
  var a=document.activeElement;
  var inUse=!!a && a!==document.body && a!==document.documentElement && a!==b && document.contains(a) &&
    a.getClientRects().length>0 && !(a.closest && (a.closest('#splash') || a.closest('.leaflet-popup')));
  if(inUse) return;
  b.setAttribute('tabindex','-1');
  try{ b.focus({preventScroll:true}); }catch(e){ b.focus(); }
}
/* color_mode (the dark-mode toggle) is intentionally NOT here: it only re-themes
   the page, it never re-binds data, so raising the working veil on it was a false
   load. The veil now fires only on genuinely data-bound changes. */
var WC_HEAVY=['site','analyte_secondary','dates','preset','cor_method','ts_mode','site_b','swap','full_range'];
/* (the shiny:inputchanged / shiny:idle veil listeners live in APP_LISTENERS_JS) */
")

## ---- JS: delegated listeners, each registration isolated ------------------
# Its own <script> tag, and every registration in its own try{}, so one bad line
# (or a missing global) cannot stop the rest from binding.
APP_LISTENERS_JS <- HTML("
/* phone width -> input$client_w (debounced) */
try { window.addEventListener('resize', function(){ clearTimeout(window.__rt);
  window.__rt=setTimeout(function(){ Shiny.setInputValue('client_w', window.innerWidth, {priority:'event'}); },250); });
} catch(e){}

/* Any tab becoming visible: nudge a resize so a DataTable or Plotly that
   initialised in a hidden (0-width) tab recomputes its width (e.g. the Search
   results table, which renders before its tab is ever shown). */
try { document.addEventListener('shown.bs.tab', function(){
  setTimeout(function(){ try { window.dispatchEvent(new Event('resize')); } catch(e){} }, 60); });
} catch(e){}

/* working veil: raise on a heavy input change, clear when Shiny goes idle */
try { $(document).on('shiny:inputchanged', function(e){
  if (window.WC_HEAVY && WC_HEAVY.indexOf(e.name)>=0 && window.wcVeilOn) wcVeilOn(); }); } catch(e){}
try { $(document).on('shiny:idle', function(){ if (window.wcVeilOff && !window.wcHold) wcVeilOff(); }); } catch(e){}
/* a site load's hold waits for the context band to name the site */
try { document.addEventListener('DOMContentLoaded', function(){
  var b = document.getElementById('context_band');
  if (b && window.MutationObserver)
    new MutationObserver(function(){ if (window.wcVeilSettle) wcVeilSettle(); })
      .observe(b, { childList: true, subtree: true, characterData: true });
}); } catch(e){}

/* first visit: the splash mascot waves hello once (localStorage-gated) */
try { document.addEventListener('DOMContentLoaded', function(){
  try {
    if (localStorage.getItem('smtMascotSeen') === '1') return;
    var g = document.querySelector('.splash-guide');
    if (g) {
      g.classList.add('wave');
      localStorage.setItem('smtMascotSeen', '1');
      setTimeout(function(){ g.classList.remove('wave'); }, 3300);
    }
  } catch (e) {}
}); } catch(e){}

/* dismiss the corner nudge once the user engages a site */
try { $(document).on('shiny:inputchanged', function(e){
  if (e.name === 'site' || e.name === 'preset') {
    var g = document.getElementById('splashGuide'); if (g) g.style.display = 'none';
  }
}); } catch(e){}
try { $(document).on('mousedown', '#map', function(){
  var g = document.getElementById('splashGuide'); if (g) g.style.display = 'none';
}); } catch(e){}

/* Search-the-network: a 'Go to site' button or the site-code link loads that
   site. Delegated so it works for every DT redraw. */
try { $(document).on('click', '.search-go, .search-go-link', function(e){
  e.preventDefault();
  var s = this.getAttribute('data-site'); if (!s) return;
  if (window.wcVeilOn) wcVeilOn();
  Shiny.setInputValue('searchGo', s, {priority:'event'});
}); } catch(e){}

/* browser Back / Forward: hand the server the URL it now shows (Shiny's own
   clientData url_search goes stale after pushState, see the server note) */
try { window.addEventListener('popstate', function(){
  try { Shiny.setInputValue('wc_nav', window.location.search || '', {priority:'event'}); } catch(err){}
}); } catch(e){}

/* name every Shiny modal after its title (aria-labelledby) */
try { document.addEventListener('shown.bs.modal', function(e){
  try {
    var m = e.target; if (!m || m.id !== 'shiny-modal') return;
    var t = m.querySelector('.modal-title'); if (!t) return;
    if (!t.id) t.id = 'shiny-modal-title';
    m.setAttribute('aria-labelledby', t.id);
  } catch(err){}
}); } catch(e){}

/* keyboard activation for non-button controls: Enter or Space on an element
   marked [data-kbd-activate] (or a .vb-door) clicks it. Native buttons are
   skipped, a link only takes Space (Enter already follows it), and a key
   already handled by an inline handler is left alone. */
try { document.addEventListener('keydown', function(e){
  if (e.defaultPrevented) return;
  var k = e.key; if (k !== 'Enter' && k !== ' ' && k !== 'Spacebar') return;
  var t = e.target; if (!t || !t.matches || !t.matches('[data-kbd-activate], .vb-door')) return;
  var tag = (t.tagName || '').toLowerCase();
  if (tag === 'button' || tag === 'input' || tag === 'select' || tag === 'textarea') return;
  if (tag === 'a' && k === 'Enter') return;
  e.preventDefault();
  t.click();
}); } catch(e){}
")

# The app mascot — a flat (no-gradient, no-id so it's safely reusable) cute water
# droplet in the aqua accent. Used as the loading spinner, the splash guide, and
# the celebration hop. The eyes are classed so the CSS can blink them.
MASCOT_CRITTER <- htmltools::HTML(paste0(
  '<svg class="mascot" viewBox="0 0 120 120" aria-hidden="true">',
  '<path d="M60,16 C36,52 28,72 60,98 C92,72 84,52 60,16 Z" fill="#46c6da"/>',
  '<ellipse cx="48" cy="54" rx="6" ry="11" fill="#ffffff" opacity=".4" transform="rotate(-18 48 54)"/>',
  '<g class="mascot-eyes"><circle cx="50" cy="64" r="6.5" fill="#0a2230"/><circle cx="70" cy="64" r="6.5" fill="#0a2230"/>',
  '<circle cx="48" cy="61.5" r="2.4" fill="#ffffff"/><circle cx="68" cy="61.5" r="2.4" fill="#ffffff"/></g>',
  '</svg>'))

## ---- Shell provenance lines (splash, context band, footer, About) --------
# One source for "Data through ..." so the splash, the context band, the footer
# and the About modal can never disagree about the bundle they describe.
DATA_THROUGH <- as.character(D$built$data_through %||% NA_character_)
data_through_txt <- function() {
  if (is.na(DATA_THROUGH) || !nzchar(DATA_THROUGH)) return("Data through: not recorded")
  pf <- neon_release_info(D$built)$provisional_from
  paste0("Data through ", DATA_THROUGH,
         if (!is.na(pf)) paste0(" · includes provisional data from ", pf) else "")
}
# a persistent amber banner when the bundle was built from a partial pull
partial_banner <- function() {
  if (!isTRUE(D$built$partial)) return(NULL)
  div(class = "partial-banner", role = "status", bs_icon("exclamation-triangle-fill"),
      " Partial dataset: this bundle was built from the sites cached so far, so counts cover the available data, not the full product.")
}
app_footer <- function() {
  tags$footer(class = "app-footer",
    tags$p(HTML("Built by <b>Desert Data Labs</b> · Tucson, AZ · ",
                "<a href='mailto:desertdatalabs@gmail.com'>desertdatalabs@gmail.com</a>")),
    tags$p("Not affiliated with NEON, Battelle, or the NSF."),
    tags$p(HTML("Data from the National Ecological Observatory Network (NEON), a program of the U.S. National Science Foundation operated by Battelle, used under ",
                "<a href='https://creativecommons.org/licenses/by/4.0/' target='_blank' rel='noopener'>CC BY 4.0</a>. ",
                "Summary metrics are derived here; the underlying measurements are unaltered.")),
    tags$p(data_through_txt()),
    lapply(neon_citation_lines(D$built), function(l) tags$p(class = "cite", l)))
}

#======================================================================
# UI
#======================================================================
ui <- page_fillable(
  # title must be a plain string: page_fillable() writes it into <title>, so a
  # tagList with an icon put raw '<svg ...' in the browser tab (audit item 21).
  # window_title is not a page_fillable() argument and landed on <body>.
  title = "NEON Water Chemistry · Analyte Viewer",
  lang = "en",
  theme = aqua_theme,
  # page_fillable() has no `fillable` argument (it landed on <body> as an
  # attribute). The page scrolls because of the "PAGE MUST SCROLL" CSS above, and
  # every chart carries an explicit height, so nothing here depends on fill.
  tags$head(tags$script(APP_JS), tags$script(APP_LISTENERS_JS),
            tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
            tags$meta(name = "ddl-app-ready", content = "water-chemistry-v1"),
            tags$meta(name = "ddl-runtime-receipt", content = WATER_RUNTIME_RECEIPT),
            # Client-side Google Fonts delivery (non-blocking, display=swap) — the theme
            # names Inter/Inter Tight as plain families (no server-side font_google
            # download at boot); the real glyphs load here in the browser. See §4 note above.
            tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
            tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
            tags$link(rel = "stylesheet",
                      href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Inter+Tight:wght@500;600;700;800&display=swap")),
  # first focusable element in the body: jump past the top bar to the content
  tags$a(href = "#main", class = "visually-hidden-focusable skip-link", "Skip to main content"),
  useShinyjs(),   # show/hide("splash") <-> show/hide("mainTabsWrap") gates the map-first flow

  # client-side 'working' overlay (shown on heavy interactions, hidden on idle)
  tags$div(id = "wcOverlay", tags$div(class = "wc-spin mascot-spin", MASCOT_CRITTER), tags$div(class = "wc-msg", "Updating…")),

  # in-app mascot splash guide — a friendly corner nudge; first-visit wave + dismiss on first interaction (JS below)
  tags$div(id = "splashGuide", class = "splash-guide",
           tags$div(class = "sg-bubble", "Pick a site to start"),
           tags$div(class = "sg-mascot", MASCOT_CRITTER)),

  # ---- persistent top control bar (theme + about/help) -------------------
  # v2 flow: the sidebar is gone. The picker map on the Explore tab IS how you
  # select a site (its select panel carries the same site/date/analyte ids).
  # The two controls that must stay reachable everywhere — the theme toggle and
  # the About/How-it-works dialog — live in this slim top-right bar.
  div(class = "top-bar",
    div(class = "top-bar-brand",
      tags$span(class = "tb-mark", bs_icon("droplet-half")),
      tags$span(class = "tb-title", "Water Chemistry · Analyte Viewer")),
    div(class = "top-bar-actions",
      tags$a(class = "tb-suite", href = "https://tgilbert14.github.io/NEON-Driver-Cascade/",
             target = "_blank", rel = "noopener",
             bs_icon("diagram-3"), "Whole suite: Response Atlas"),
      actionButton("about", tagList(bs_icon("question-circle"), tags$span(class = "tb-label", "How it works")),
                   class = "btn-outline-secondary btn-sm tb-help", `aria-label` = "How it works"),
      div(class = "tb-theme",
        tags$span(class = "tb-theme-lab", bs_icon("circle-half")),
        input_dark_mode(id = "color_mode", mode = "light")))   # DEFAULT LIGHT (dark info-boxes on a light page)
  ),

  # =====================================================================
  # MAP-FIRST SPLASH (sibling pattern). Visible at startup; entering a site
  # hides it and shows #mainTabsWrap. ALL the original control input ids live
  # here (site, dates, full_range, analyte_main, swap, analyte_secondary,
  # preset, armed, qc_chip) plus the relocated leafletOutput("map") — so the
  # server's selection / load / preset / map logic is untouched, only moved.
  # =====================================================================
  tags$main(id = "main", tabindex = "-1",
  div(id = "splash",
    partial_banner(),
    div(class = "app-hero app-hero-splash",
      h1(class = "app-title", "NEON Water Chemistry · Analyte Viewer",
         span(class = "title-tag", "unofficial")),
      p(class = "app-subtitle",
        "NEON's labs measure the chemistry of streams, rivers and lakes across the country. ",
        "This app reads one aquatic site at a time and compares any two analytes over its full record.")),
    p(class = "data-through", data_through_txt()),
    p(class = "splash-orient",
      tags$b("Tap a site on the map"), " (coloured by the analyte you choose) to explore it, or pick one by name below. ",
      tags$b(paste0(nrow(site_tbl), " aquatic sites"), .noWS = "after"), ", from desert streams to arctic lakes."),

    # FLAGSHIP — the best 3 seconds: load Sycamore Creek + the flagship pair and
    # land straight on the Relationship fit (r ~ 0.86).
    div(class = "flagship-wrap",
      actionButton("flagship",
        tagList(bs_icon("stars"),
                tags$span(class = "fb-text",
                  tags$span(class = "fb-main", "Try the flagship example"),
                  tags$span(class = "fb-sub", "Sycamore Creek · specific conductance vs ANC · r ≈ 0.86"))),
        class = "btn btn-lg flagship-btn")),

    # THE MAP AS HERO — colour-by selector above it (this IS the main analyte on
    # load), then the relocated leafletOutput("map").
    div(class = "splash-colour-by",
      selectizeInput("analyte_main", label = tagList(bs_icon("droplet"), " Colour the map by"),
                     choices = analyte_choices(site_present(DEF_SITE)),
                     selected = DEF_A[1], width = "100%")),
    div(class = "splash-map-wrap",
      withSpinner(leafletOutput("map", height = 540), type = 8, color = "#0E7C9B", hide.ui = TRUE)),
    # name both cases draw_site_markers() greys out: no value, or mostly below DL,
    # and say how the median is taken (output$map_hint)
    div(class = "splash-map-hint", bs_icon("palette"), " ", textOutput("map_hint", inline = TRUE)),

    # BY-NAME PANEL (the by-name path) — site + date window + an Explore button.
    div(class = "select-panel",
      div(class = "sp-head", bs_icon("sliders"),
          " Or pick a site by name, and set the date window"),
      div(class = "sp-row",
        div(class = "sp-field",
          selectizeInput("site", label = tagList(bs_icon("pin-map-fill"), " Field site"),
                         choices = SITE_CHO, selected = DEF_SITE, width = "100%",
                         options = list(placeholder = "Type to search sites…"))),
        div(class = "sp-field sp-field-date",
          dateRangeInput("dates", label = tagList(bs_icon("calendar3"), " Date range"),
                         format = "yyyy-mm", startview = "year",
                         start = DEF_SPAN[1], end = DEF_SPAN[2]),
          div(class = "sp-date-sub",
            actionLink("full_range", "Use full record", class = "info-link"),
            span(class = "scope-note", textOutput("date_hint", inline = TRUE))))),
      actionButton("loadBtn", tagList(bs_icon("water"), " Explore this site"),
                   class = "btn-primary btn-lg load-btn sp-load", onclick = "if(window.wcVeilOn)wcVeilOn();")),

    # COLLAPSED 'Fine-tune the comparison' — keeps the secondary analyte + swap +
    # preset inputs in the DOM (just inside a closed <details>) so server logic is
    # unaffected; an advanced user can set the pair before loading.
    tags$details(class = "tune-details",
      tags$summary(
        tags$span(class = "site-browse-summary",
          bs_icon("sliders2"),
          tags$span("Fine-tune the comparison (optional)"),
          tags$span(class = "sb-chevron", bs_icon("chevron-down")))),
      div(class = "tune-body",
        div(class = "sp-row sp-row-analytes",
          div(class = "sp-field",
            selectizeInput("analyte_secondary", label = tagList(bs_icon("droplet-half"), " Compare the main analyte against"),
                           choices = analyte_choices(site_present(DEF_SITE)),
                           selected = DEF_A[2], width = "100%")),
          div(class = "sp-swap",
            actionButton("swap", tagList(bs_icon("arrow-left-right"), " swap"),
                         class = "btn-sm btn-outline-secondary"))),
        div(class = "sp-row sp-row-preset",
          div(class = "sp-field",
            selectInput("preset", label = tagList(bs_icon("lightbulb"), " Jump to a preset comparison"),
                        choices = c("Custom…" = "", setNames(names(PRESETS), names(PRESETS))),
                        selected = names(PRESETS)[1], width = "100%")),
          div(class = "sp-preset-note scope-note", "Sets both analytes to a meaningful pair.")),
        div(class = "sp-armed scope-note", bs_icon("crosshair"), " ", textOutput("armed", inline = TRUE),
            uiOutput("qc_chip", inline = TRUE)))),

    # Browse-all-sites — CLOSED-by-default list (same input$pickFromList path).
    tags$details(class = "site-browse",
      tags$summary(
        tags$span(class = "site-browse-summary",
          bs_icon("list-ul"),
          tags$span(paste0("Browse all ", nrow(site_tbl), " sites as a list")),
          tags$span(class = "sb-chevron", bs_icon("chevron-down")))),
      div(class = "site-browse-grid",
        lapply(seq_len(nrow(site_tbl)), function(i)
          tags$a(class = "site-browse-link", href = "#",
            onclick = sprintf(
              "if(window.wcVeilOn)wcVeilOn();Shiny.setInputValue('pickFromList','%s',{priority:'event'});return false;",
              site_tbl$site[i]),
            tags$b(site_tbl$site[i]),
            sprintf(" · %s ", site_tbl$siteName[i]),
            tags$span(class = "sb-meta",
              paste0(site_tbl$state[i] %|na|% site_tbl$domain[i] %|na|% "NEON",
                     " · ", format(ifelse(is.na(site_tbl$n_obs[i]), 0L, site_tbl$n_obs[i]),
                                   big.mark = ","), " obs"))))))
  ),

  # =====================================================================
  # MAIN TABS — hidden at startup; shown once a site is entered. Wraps the
  # summary strip + context band + the analysis tabs. (The map + select panel
  # are now on the splash above, so the old "Explore" tab is gone; a new
  # "Overview" home-nav grid leads instead.)
  # =====================================================================
  hidden(div(id = "mainTabsWrap",

  partial_banner(),

  # Summary strip, wrapped as a self-describing card (caption + Save card PNG)
  div(id = "wcCardNode", class = "wc-card-node",
    uiOutput("summary_strip"),
    div(class = "wc-card-foot",
      uiOutput("wc_card_caption", class = "wc-card-caption"),
      div(class = "wc-card-actions",
        tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                    `data-wc-action` = "save-card",
                    bs_icon("camera"), " Save card (PNG)")))),

  # server-rendered context band: current site + analytes, with a "Change site"
  # control (re-shows the picker splash) and a "Report" download. This carries
  # the old sidebar's "what am I looking at + how do I switch" role.
  uiOutput("context_band"),

  navset_card_tab(
    id = "main_tabs",
    nav_panel(
      "Overview", icon = bs_icon("compass"),
      # quick-jump grid to the best parts (Inverts/Small-Mammal home-nav pattern)
      div(class = "home-nav",
        actionButton("goRelationship", tagList(bs_icon("rulers"), div("Compare two analytes"), tags$small("the relationship + its fit")), class = "home-btn home-btn-star"),
        actionButton("goCompare", tagList(bs_icon("graph-up"), div("Through time"), tags$small("two analytes on one axis")), class = "home-btn"),
        actionButton("goSeasonal", tagList(bs_icon("calendar3"), div("Seasonal pattern"), tags$small("monthly cycle + STL trend")), class = "home-btn"),
        actionButton("goSearch", tagList(bs_icon("search"), div("Search the network"), tags$small("find sites by threshold")), class = "home-btn"),
        actionButton("goTwoSites", tagList(bs_icon("signpost-split"), div("Two sites"), tags$small("the same analyte, two places")), class = "home-btn")),
      card(full_screen = TRUE,
        card_header("About this site's record"),
        div(class = "p-2",
          uiOutput("overview_scope"),
          tags$p(class = "scope-note", style = "margin-bottom:0",
            bs_icon("shield-check"),
            HTML(" <b>How the numbers are handled:</b> every statistic shows its sample size. Correlations default to Spearman, with a 95% interval and a reliability flag under 8 paired samples. The seasonal view is an STL decomposition of the monthly record, not a forecast. Below-detection samples are counted and marked, including those NEON reports without a value. A value is left out of fits, trends, the predictor, the map and search when it is above its analyte ceiling (the larger of the network 99.9th percentile and 50 times the network median; for conductance, TDS, ANC, DIC and the major ions, the larger of the site's own 99.5th percentile and 30 times its median once the site has 8 values) or outside a physical range: specific conductance at or below 0.5 µS/cm, field dissolved oxygen below 0 or above 25 mg/L, water temperature at or below −1 or above 40 °C. Every excluded value stays in the tidy CSV, flagged implausible_extreme."))))
    ),
    nav_panel(
      "Compare", icon = bs_icon("graph-up"),
      card(full_screen = TRUE,
        card_header(div(class = "d-flex justify-content-between align-items-center gap-3 flex-wrap",
                        span("Two analytes through time"),
                        div(class = "d-flex align-items-center gap-2",
                            radioButtons("ts_mode", NULL, inline = TRUE,
                              choices = c("Normalized" = "norm", "Dual axis (raw)" = "dual"),
                              selected = "norm"), info_link("info_compare")))),
        uiOutput("preset_reason"),
        uiOutput("ts_note"),
        wc_pin_box("compare",
          withSpinner(plotlyOutput("ts", height = 440), type = 8, color = "#0E7C9B", hide.ui = TRUE)),
        card_footer(class = "scope-note",
          span(textOutput("ts_footer", inline = TRUE)), " · ",
          actionLink("goto_seasonal", "see its seasonal pattern →", class = "info-link"), " · ",
          actionLink("hs_compare", "How this site was sampled", class = "info-link")))
    ),
    nav_panel(
      "Relationship", icon = bs_icon("rulers"),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
        card(full_screen = TRUE,
          card_header(div(class = "d-flex justify-content-between align-items-center gap-3",
                          span("Regression"), info_link("info_relationship"))),
          wc_pin_box("relationship",
            withSpinner(plotlyOutput("reg", height = 420), type = 8, color = "#0E7C9B", hide.ui = TRUE))),
        card(card_header("Fit statistics"),
          uiOutput("reg_stats"),
          card_footer(class = "scope-note",
            "OLS on date-paired samples; correlation is not causation, and repeated-measures p-values are optimistic. ",
            actionLink("hs_rel", "How this site was sampled", class = "info-link"))))
    ),
    nav_panel(
      "Correlations", icon = bs_icon("bar-chart-steps"),
      card(full_screen = TRUE,
        card_header(div(class = "d-flex justify-content-between align-items-center gap-3 flex-wrap",
                        span("Main analyte vs every other analyte"),
                        div(class = "d-flex align-items-center gap-2 flex-wrap",
                            checkboxInput("cor_bh", "Adjusted p", value = FALSE, width = "auto"),
                            radioButtons("cor_method", NULL, inline = TRUE,
                              choices = c("Spearman" = "spearman", "Pearson" = "pearson"),
                              selected = "spearman"),
                            help_pop("spearman", "Spearman vs Pearson"),
                            help_pop("censor", "Below-detection handling"),
                            info_link("info_correlations")))),
        withSpinner(plotlyOutput("cor_lolli", height = 540), type = 8, color = "#0E7C9B", hide.ui = TRUE),
        tags$details(class = "cor-table-details",
          tags$summary(class = "site-browse-summary",
            bs_icon("table"), tags$span("Show all analytes"),
            tags$span(class = "sb-chevron", bs_icon("chevron-down"))),
          div(style = "min-height:340px; overflow-x:auto",
              withSpinner(DTOutput("cor_table"), type = 8, color = "#0E7C9B", hide.ui = TRUE))),
        card_footer(class = "scope-note", HTML(
          "Top 18 shown above (open <b>Show all analytes</b> for the full table). <b style='color:#0E7C9B'>Teal</b> = reliable,
           <b style='color:#9aa0a6'>grey</b> = under 8 paired samples, 25% or more below detection, or paired samples on both sides
           of a method, detection-limit or site change (the full table names it). Computed on
           co-sampled dates only; screening many analytes at once inflates chance findings, so treat them as hypothesis-generating,
           not confirmatory. Tick <b>Adjusted p</b> to add Benjamini-Hochberg false-discovery q and an effective-n p-value to the full table. "),
          actionLink("hs_cor", "How this site was sampled", class = "info-link")))
    ),
    nav_panel(
      "Seasonal pattern", icon = bs_icon("calendar3"),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(full_screen = TRUE,
          card_header(div(class = "d-flex justify-content-between align-items-center gap-3",
                          span("Monthly climatology"), info_link("info_seasonal"))),
          withSpinner(plotlyOutput("clim", height = 380), type = 8, color = "#0E7C9B", hide.ui = TRUE)),
        card(full_screen = TRUE,
          card_header("Seasonal-trend decomposition (STL)"),
          withSpinner(plotlyOutput("stl", height = 430), type = 8, color = "#0E7C9B", hide.ui = TRUE),
          card_footer(class = "scope-note",
            "Descriptive of the real monthly record, not a calibrated forecast; needs at least 24 months. ",
            actionLink("hs_seasonal", "How this site was sampled", class = "info-link")))),
      # This site's climate driver: one yearly response (a switch where both
      # conductance and DOC have a stated driver) against the weather at the
      # sampling point. The details open from the footer link. Left out when the
      # climate layer or the yearly feed did not load (the log says which).
      if (!is.null(CLIM) && !is.null(CLIM_FEED)) card(class = "drv-card",
        card_header(div(class = "d-flex justify-content-between align-items-center gap-2 flex-wrap",
                        span(bs_icon("cloud-sun"), " This site's climate driver"),
                        uiOutput("drv_switch", inline = TRUE))),
        uiOutput("drv_card"),
        card_footer(class = "scope-note",
          actionLink("drv_detail", "Why this driver, and the water years behind it", class = "info-link")))
    ),
    nav_panel(
      "Predictor", icon = bs_icon("cpu"),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        card(card_header(div(class = "d-flex justify-content-between align-items-center gap-3",
                             span("Estimate the main analyte"), info_link("info_predictor"))),
          uiOutput("pred_intro"), uiOutput("pred_sliders")),
        card(card_header("Prediction"),
          uiOutput("pred_out"),
          withSpinner(plotlyOutput("pred_ctx", height = 240), type = 8, color = "#0E7C9B", hide.ui = TRUE),
          card_footer(class = "scope-note",
            "glm on the 3 best-correlated analytes, with cross-validated RMSE; an interpolation aid, not a sensor. ",
            actionLink("hs_pred", "How this site was sampled", class = "info-link"))))
    ),
    nav_panel(
      "Two sites", icon = bs_icon("signpost-split"),
      card(full_screen = TRUE,
        card_header(div(class = "d-flex justify-content-between align-items-center gap-3 flex-wrap",
          span("Same analyte, two sites"),
          div(class = "d-flex align-items-center gap-2",
              span(class = "scope-note", "vs"),
              selectizeInput("site_b", NULL, choices = SITE_CHO, selected = DEF_SITE_B, width = "240px")))),
        uiOutput("two_sites_note"),
        withSpinner(plotlyOutput("two_sites", height = 480), type = 8, color = "#0E7C9B", hide.ui = TRUE),
        card_footer(class = "scope-note", "The main analyte at the selected site vs a second site, over the same date window. ",
          actionLink("hs_two", "How this site was sampled", class = "info-link")))
    ),
    nav_panel(
      "Search", value = "search", icon = bs_icon("search"),
      card(full_screen = TRUE,
        card_header(div(class = "d-flex justify-content-between align-items-center gap-3 flex-wrap",
          span("Search the network"),
          radioButtons("search_mode", NULL, inline = TRUE,
            choices = c("By threshold" = "threshold", "Highest / lowest" = "rank"),
            selected = "threshold"))),
        tags$p(class = "scope-note", style = "margin:.2rem 0 .8rem",
          "Find sites by their water chemistry across the whole network, then jump to one. ",
          if (SEARCH_MB) paste0(
            "Each value is a site's median over its bundled record with each calendar month weighted equally, ",
            "because NEON times about half of stream samples to flow events; implausible extremes are excluded. ")
          else "Each value is a site's median over its bundled record; implausible extremes are excluded. ",
          "Below-detection samples count at their reported detection-limit value, and their share is shown."),

        # ---- the query controls -------------------------------------------
        div(class = "select-panel",
          div(class = "sp-row",
            div(class = "sp-field",
              selectizeInput("search_analyte", label = tagList(bs_icon("droplet"), " Analyte"),
                             choices = SEARCH_ANALYTE_CHO, selected = SEARCH_DEF_ANALYTE,
                             width = "100%",
                             options = list(placeholder = "Type to search analytes…"))),
            conditionalPanel("input.search_mode == 'threshold'",
              class = "sp-field",
              selectInput("search_op", label = tagList(bs_icon("funnel"), " Where the site median is"),
                          choices = c("greater than ( > )" = "gt", "less than ( < )" = "lt",
                                      "between" = "between"),
                          selected = "gt", width = "100%")),
            conditionalPanel("input.search_mode == 'rank'",
              class = "sp-field",
              selectInput("search_rank", label = tagList(bs_icon("sort-down"), " Show"),
                          choices = c("Highest first" = "high", "Lowest first" = "low"),
                          selected = "high", width = "100%"))),
          conditionalPanel("input.search_mode == 'threshold'",
            div(class = "sp-row",
              div(class = "sp-field", uiOutput("search_val1_ui")),
              conditionalPanel("input.search_op == 'between'",
                class = "sp-field", uiOutput("search_val2_ui")))),
          div(class = "sp-armed scope-note", bs_icon("crosshair"), " ",
              textOutput("search_summary", inline = TRUE))),

        uiOutput("search_empty"),
        uiOutput("search_note"),
        div(style = "overflow-x:auto; width:100%",
            DTOutput("search_table", width = "100%")),
        card_footer(class = "scope-note",
          "Click a site code, or its ", tags$b("Go to site"), " button, to load it from the bundle and open it on the map. ",
          if (SEARCH_MB) "Median = the median of the 12 monthly medians, each calendar month weighted equally; hover it for the plain sample median. "
          else "Median = the site's sample median. ",
          "n = plausibility-gated samples at that site (for the nutrients, from 2019-07-01 on); below-DL = share reported below the analytical detection limit. ",
          "Rows 25% or more below detection are greyed; over half, the median is not shown."))
    ),
    nav_panel(
      "Data", icon = bs_icon("table"),
      card(full_screen = TRUE,
        card_header(div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Data table & downloads"),
          div(class = "btn-group btn-group-sm",
              downloadButton("dl_report", "PDF report", class = "btn-sm btn-primary"),
              downloadButton("dl_long", "Tidy CSV", class = "btn-sm btn-outline-primary"),
              downloadButton("dl_wide", "Wide CSV", class = "btn-sm btn-outline-secondary"),
              downloadButton("dl_dict", "Dictionary", class = "btn-sm btn-outline-secondary"),
              downloadButton("dl_codebook", "Codebook", class = "btn-sm btn-outline-secondary"),
              downloadButton("dl_qc_report", "QC report (CSV)", class = "btn-sm btn-outline-secondary"),
              info_link("info_data")))),
        withSpinner(DTOutput("data_table"), type = 8, color = "#0E7C9B", hide.ui = TRUE))
    )
  )
  )),  # close div(id="mainTabsWrap") + hidden()
  ),   # close tags$main(id="main")

  # page footer: who built it, the licence, and NEON's citation for this bundle
  app_footer(),

  # ---- pin cards, card PNG and QC flags (W5; keep these the LAST arguments) ----
  tags$style(HTML("
    .wc-pinnable { position:relative; }
    .wc-pin-toolbar { display:flex; flex-wrap:wrap; justify-content:flex-end; gap:.35rem; margin:.25rem 0 .35rem; }
    .wc-pin-toolbar .btn { font-size:.78rem; padding:.15rem .5rem; }
    svg.wc-pin-lines { position:absolute; inset:0; width:100%; height:100%; pointer-events:none; overflow:visible; z-index:20; }
    .wc-pin-line { stroke:#d6a31c; }
    .wc-pin-dot { fill:#d6a31c; stroke:#0b2a3a; }
    .wc-pin { position:absolute; z-index:25; max-width:min(260px, 80vw); background:#0b2a3a; color:#eef7fb;
      border:1px solid #d6a31c; border-radius:8px; padding:.45rem .6rem .5rem; font-size:.8rem; line-height:1.3;
      box-shadow:0 6px 18px rgba(11,42,58,.28); transform-origin:top left; cursor:grab; touch-action:none; user-select:none; }
    .wc-pin:focus-visible { outline:3px solid #6ee6f0; outline-offset:2px; }
    .wc-pin.wc-pulse { animation:wcPulse .6s ease; }
    @keyframes wcPulse { 0%,100% { box-shadow:0 6px 18px rgba(11,42,58,.28); } 50% { box-shadow:0 0 0 4px rgba(214,163,28,.55); } }
    @media (prefers-reduced-motion: reduce) { .wc-pin.wc-pulse { animation:none; outline:2px solid #d6a31c; } }
    .wc-pin-close { position:absolute; top:2px; right:4px; border:0; background:transparent; color:#eef7fb;
      font-size:1.1rem; line-height:1; padding:.1rem .3rem; border-radius:4px; cursor:pointer; }
    .wc-pin-close:hover, .wc-pin-close:focus-visible { background:rgba(255,255,255,.15); outline:2px solid #6ee6f0; }
    .wc-pin-resize { position:absolute; right:1px; bottom:1px; width:12px; height:12px; cursor:nwse-resize; opacity:.6;
      background:linear-gradient(135deg, transparent 50%, #d6a31c 50%); border-bottom-right-radius:6px; }
    .wc-pin-t { font-weight:700; margin:0 1.2rem .2rem 0; color:#ffd98a; }
    .wc-pin-r { display:flex; gap:.4rem; justify-content:space-between; }
    .wc-pin-k { color:#b9d3e2; }
    .wc-pin-v { font-variant-numeric:tabular-nums; text-align:right; }
    [data-bs-theme='dark'] .wc-pin { background:#eef7fb; color:#0b2a3a; box-shadow:0 6px 18px rgba(0,0,0,.45); }
    [data-bs-theme='dark'] .wc-pin-close { color:#0b2a3a; }
    [data-bs-theme='dark'] .wc-pin-close:hover, [data-bs-theme='dark'] .wc-pin-close:focus-visible { background:rgba(11,42,58,.1); }
    [data-bs-theme='dark'] .wc-pin-t { color:#7a5a10; }
    [data-bs-theme='dark'] .wc-pin-k { color:#3d5a6c; }
    [data-bs-theme='dark'] .wc-pin-dot { stroke:#eef7fb; }
    .wc-card-node { position:relative; }
    .wc-card-foot { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:.4rem; margin:.15rem 0 .5rem; }
    .wc-card-caption { font-size:.78rem; color:#4a6072; }
    [data-bs-theme='dark'] .wc-card-caption { color:#b9d3e2; }
    .wc-card-actions .btn { font-size:.78rem; padding:.15rem .5rem; }
    .wc-toast { position:fixed; right:1rem; bottom:1rem; z-index:4000; max-width:min(360px, 90vw); padding:.5rem .8rem;
      border-radius:8px; background:#0b2a3a; color:#eef7fb; font-size:.85rem; box-shadow:0 6px 18px rgba(0,0,0,.25);
      opacity:0; visibility:hidden; transition:opacity .15s; }
    .wc-toast.wc-toast-show { opacity:1; visibility:visible; }
    .wc-toast.wc-toast-err { background:#8a1c1c; }
    .qc-flag-high { background:rgba(178,34,34,.14) !important; color:#8a1c1c !important; }
    .qc-flag-warn { background:rgba(214,163,28,.18) !important; color:#7a5a10 !important; }
    .qc-flag-info { background:rgba(14,124,155,.10) !important; color:#0b5a70 !important; cursor:default; }
    .qc-flag-info .bi { color:#0e7c9b !important; }
    [data-bs-theme='dark'] .qc-flag-high { background:rgba(255,120,120,.16) !important; color:#ffb3b3 !important; }
    [data-bs-theme='dark'] .qc-flag-warn { background:rgba(255,210,74,.16) !important; color:#ffd98a !important; }
    [data-bs-theme='dark'] .qc-flag-warn .bi { color:#ffd24a !important; }
    [data-bs-theme='dark'] .qc-flag-info { background:rgba(110,230,240,.10) !important; color:#b9e9f0 !important; }
    [data-bs-theme='dark'] .qc-flag-info .bi { color:#6ee6f0 !important; }
    @media (max-width: 575.98px) { .wc-pin-toolbar { justify-content:flex-start; } .wc-pin { font-size:.76rem; } }
  ")),
  # vendored capture library; the CDN copy loads only if the vendored file fails
  tags$script(src = "vendor/html-to-image-1.11.11.js",
              `data-cdn` = "https://cdn.jsdelivr.net/npm/html-to-image@1.11.11/dist/html-to-image.js",
              onerror = "var s=document.createElement('script');s.src=this.getAttribute('data-cdn');document.head.appendChild(s);"),
  tags$script(src = wc_asset("pincards.js")),
  tags$script(src = wc_asset("dialog-focus.js"))
)

#======================================================================
# SERVER
#======================================================================
server <- function(input, output, session) {
  mode    <- reactive(input$color_mode %||% "light")
  # phone -> bigger chart text. client_w arrives as an event on every window
  # resize, including the ones kickMaps and the tab-shown nudge send, so a plain
  # reactive re-ran every reader each time: the picker markers were cleared and
  # redrawn twice in the second after "Change site", closing a popup just opened.
  # A reactiveVal tells its readers only when phone versus desktop changes.
  # It runs ahead of the outputs (priority), as dates_owner below does.
  narrow_now <- reactiveVal(FALSE)
  observeEvent(input$client_w, narrow_now(isTRUE((input$client_w %||% 1200) < 700)), priority = 100)
  narrow  <- function() narrow_now()
  # dates_d() is the EFFECTIVE date window. input$dates belongs to the site that
  # was selected when it last changed (dates_owner). Right after a site switch the
  # old site's window is still in input$dates until observeEvent(input$site)'s
  # updateDateRangeInput round-trips, so for that frame dates_d() returns the new
  # site's full span (exactly what that observer is about to send) instead of
  # computing the new site's numbers under the old window. No input is frozen:
  # if the update turns out to be a no-op, the owner simply stays stale and
  # dates_d() keeps returning the same span, which equals input$dates anyway.
  # (dateRangeInput fires on calendar close; no debounce needed.)
  # The owner is set before any output runs (priority). Set after them, it
  # invalidated outputs that had just run in the same flush: on a phone the
  # splash's map_hint, hidden in that same message, was then sent with its
  # earlier value, and Shiny's client refused the whole flush ("unexpected state
  # of 'invalidated'"), so the band, the summary strip and the Overview stayed on
  # the site just left.
  dates_owner <- reactiveVal(NULL)
  observeEvent(input$dates, dates_owner(isolate(input$site)), ignoreNULL = FALSE, priority = 100)
  dates_d <- reactive({
    s <- input$site; d <- input$dates
    if (!is.null(s) && s %in% D$sites_meta$site && !identical(dates_owner(), s)) site_span(s) else d
  })
  main_a  <- reactive(input$analyte_main)
  sec_a   <- reactive(input$analyte_secondary)

  # ---- delighters: session-restore / deep-link state ------------------------
  # `loaded` is TRUE only while a site is entered (the splash is hidden); it gates
  # the localStorage save + the deep-link query-string write so we never persist
  # (or advertise in the URL) a view the user is not actually looking at.
  loaded       <- reactiveVal(FALSE)
  # set TRUE for the one load the startup resolver auto-enters, so the first-visit
  # Welcome modal is suppressed for a deep-linked / resumed visitor (they came for
  # the view, not the tour). Read once by the welcome observer below.
  auto_entered <- reactiveVal(FALSE)
  # The picker map lives on #splash. When the startup resolver auto-enters a
  # deep-linked or resumed site, #splash is hidden before output$map's first value
  # reaches the client, so the leaflet binding keeps that render (and every proxy
  # call after it) as pendingRenderData until the widget's own resize() runs with
  # a non-zero size. The kickMaps handler calls that resize() once the splash is
  # visible again. Do not force a server re-render here: a second map instance
  # races the first one's pending Leaflet events ("_leaflet_pos" page errors).

  ## ---- Onboarding modal (once) ----
  observeEvent(input$welcome_seen, once = TRUE, ignoreNULL = FALSE, {
    # a deep-linked / session-resumed visitor was auto-entered straight into a
    # view; don't interrupt them with the first-visit tour. The deep-link case is
    # read SYNCHRONOUSLY off the URL so it never races the startup resolver (which
    # sets auto_entered); a resume implies a returning visitor (welcome_seen=="1",
    # already suppressed by the first clause).
    dl <- parseQueryString(session$clientData$url_search %||% "")
    deep_linked <- !is.null(dl$site) && dl$site %in% D$sites_meta$site
    # a localStorage resume also auto-enters; its payload (input$wc_restore) arrives
    # in the SAME shiny:connected flush, so read it directly (isolated, no race) and
    # skip the tour for a resumed visitor too.
    resuming <- FALSE
    raw <- isolate(input$wc_restore)
    if (!is.null(raw) && nzchar(raw)) {
      stt <- tryCatch(jsonlite::fromJSON(raw), error = function(e) NULL)
      resuming <- !is.null(stt) && !is.null(stt$site) && length(stt$site) == 1 &&
                  stt$site %in% D$sites_meta$site
    }
    if (!identical(input$welcome_seen, "1") && !isTRUE(auto_entered()) &&
        !deep_linked && !resuming) {
      showModal(modalDialog(
        title = "Welcome to the NEON Analyte Viewer", easyClose = TRUE,
        tags$p("Pick one NEON aquatic site, then compare any two of its analytes through time, against each other and across seasons."),
        tags$p("NEON Surface Water Chemistry data (DP1.20093.001), saved with the app."),
        footer = actionButton("start", "Start", class = "btn-primary")))
      # easyClose lets Escape or a backdrop click dismiss it without Start, so
      # mark it seen when shown: otherwise it came back on every visit
      session$sendCustomMessage("neon_set_seen", TRUE)
    }
  })
  # Start closes it (and still marks it seen): the welcome shows once per device
  observeEvent(input$start, {
    session$sendCustomMessage("neon_set_seen", TRUE)
    removeModal()
  })

  ## ---- Info modals ----
  lapply(names(INFO), function(k) {
    observeEvent(input[[paste0("info_", k)]], {
      showModal(modalDialog(title = INFO[[k]][[1]], INFO[[k]][[2]], easyClose = TRUE,
                            footer = modalButton("Close")))
    })
  })
  observeEvent(input$about, {
    showModal(modalDialog(title = "About this app & data", easyClose = TRUE, size = "l",
      footer = modalButton("Close"),
      HTML(sprintf(
        "<p>This app compares <b>analyte concentrations</b> from the NEON
         <a href='https://data.neonscience.org/data-products/DP1.20093.001' target='_blank'>Surface Water
         Chemistry</a> product across aquatic field sites. Pick a site, a date range, and two analytes;
         then explore the time series, their relationship, a correlation screen, seasonality, and a
         glm-based predictor.</p>
         <p><b>Data:</b> %s observations · %s sites · %s analytes, pulled from the NEON API and
         saved with the app as a read-only dataset (built %s). %s. The app reads this saved data rather than downloading from NEON at runtime.</p>
         %s
         <h6 class='mt-3 mb-1'>How the statistics are reported</h6>
         <p class='scope-note'>Every statistic shows its sample size; correlations default to
         Spearman with an n ≥ 8 reliability flag; the seasonal view is an STL decomposition of the
         monthly record, not a forecast; below-detection values are flagged, not hidden.</p>",
        format(D$built$n_obs %||% 0, big.mark = ","), D$built$n_sites, D$built$n_analytes,
        substr(D$built$when %||% "", 1, 10), htmltools::htmlEscape(data_through_txt()),
        if (isTRUE(D$built$partial)) "<p class='scope-note' style='color:#8a5a00'><b>Partial dataset:</b> built from the sites cached so far while the full pull was in progress; counts cover the available data, not the complete product.</p>" else "")),
      tags$h6(class = "mt-3 mb-1", "Cite the data"),
      lapply(neon_citation_lines(D$built), function(l) tags$p(class = "scope-note", style = "font-size:.8rem", l)),
      sibling_block(),
      tags$hr(),
      tags$p(class = "scope-note", style = "margin-bottom:.2rem",
        HTML("Built by <b>Desert Data Labs</b> · Tucson, AZ · ",
             "<a href='mailto:desertdatalabs@gmail.com'>desertdatalabs@gmail.com</a>")),
      tags$p(class = "scope-note", style = "font-size:.8rem",
        HTML("Data from the National Ecological Observatory Network (NEON), a U.S. National Science Foundation program operated by Battelle, used under a Creative Commons Attribution 4.0 International (CC BY 4.0) license (<a href='https://creativecommons.org/licenses/by/4.0/' target='_blank' rel='noopener'>creativecommons.org/licenses/by/4.0</a>). This app derives summary metrics from the NEON data; the underlying measurements are unaltered. Not affiliated with NEON, Battelle, or the NSF."))))
  })

  ## ---- Preset -> analytes (only members the site actually has) ----
  observeEvent(input$preset, {
    if (nzchar(input$preset %||% "")) {
      pr <- PRESETS[[input$preset]]; pres <- site_present(input$site)
      if (length(pr) != 2) return(invisible())   # unknown name: ignore, never error
      if (pr[1] %in% pres) updateSelectizeInput(session, "analyte_main", selected = pr[1])
      if (pr[2] %in% pres) updateSelectizeInput(session, "analyte_secondary", selected = pr[2])
    }
  })

  ## ---- Site change -> analyte choices + date span ----
  observeEvent(input$site, {
    # NO freezeReactiveValue here. Freezing analyte_main / analyte_secondary /
    # dates cancels every reactive that reads them for this flush, and Shiny's
    # client never resends an input whose value did not change, so when the new
    # site keeps the same analytes nothing ever thaws them: every plot stayed
    # blank after any site change (production regression, 2026-10-20). The
    # stale-pair frame is already guarded: sel_pair req()s both analytes in the
    # new site's wide frame, and the update* calls below re-run everything.
    # A cleared selectize ("") is not a site: keep the current analytes + window.
    req(input$site %in% D$sites_meta$site)
    p <- site_present(input$site)
    ch <- analyte_choices(p)
    keep_main <- if (main_a() %in% p) main_a() else pick_default_analytes(input$site)[1]
    keep_sec  <- if (sec_a()  %in% p) sec_a()  else pick_default_analytes(input$site)[2]
    updateSelectizeInput(session, "analyte_main", choices = ch, selected = keep_main)
    updateSelectizeInput(session, "analyte_secondary", choices = ch, selected = keep_sec)
    sp <- site_span(input$site)
    updateDateRangeInput(session, "dates", start = sp[1], end = sp[2])
  }, ignoreInit = TRUE)

  ## ---- Keep the preset dropdown honest: blank it when the analytes no longer match ----
  observeEvent(list(main_a(), sec_a()), {
    if (nzchar(input$preset %||% "") && !identical(c(main_a(), sec_a()), unname(PRESETS[[input$preset]])))
      updateSelectInput(session, "preset", selected = "")
  }, ignoreInit = TRUE)

  ## ---- Swap main <-> secondary ----
  observeEvent(input$swap, {
    a <- main_a(); b <- sec_a()
    updateSelectizeInput(session, "analyte_main", selected = b)
    updateSelectizeInput(session, "analyte_secondary", selected = a)
  })
  output$date_hint <- renderText({
    sp <- site_span(input$site)
    paste0(input$site, " record: ", format(sp[1], "%Y-%m"), " to ", format(sp[2], "%Y-%m"))
  })

  observeEvent(input$full_range, {
    sp <- site_span(input$site)
    updateDateRangeInput(session, "dates", start = sp[1], end = sp[2])
  })

  ## ---- Core reactives ----
  # All raw-series reactives drop implausible extremes (the gate) so no single
  # artifact blows out a z-score, an axis, a monthly mean, or the STL trend; the
  # excluded values are surfaced via the QC chip, never silently — and stay in
  # the raw long-CSV export (implausible_extreme flag) for audit.
  sel_long <- reactive({
    req(input$site, main_a(), sec_a()); d <- dates_d(); req(length(d) == 2)
    D$swc_long |> filter(site == input$site, analyte %in% c(main_a(), sec_a()),
                         collectDate >= d[1], collectDate <= d[2], !implausible)
  }) |> bindCache(input$site, main_a(), sec_a(), dates_d())

  wide_site <- reactive({
    req(input$site); d <- dates_d(); req(length(d) == 2)
    D$swc_wide |> filter(site == input$site, collectDate >= d[1], collectDate <= d[2])
  }) |> bindCache(input$site, dates_d())

  # below-detection twin of wide_site (same rows): per-site correlation censoring
  bdl_site <- reactive({
    req(input$site); d <- dates_d(); req(length(d) == 2)
    D$bdl_wide |> filter(site == input$site, collectDate >= d[1], collectDate <= d[2])
  }) |> bindCache(input$site, dates_d())

  # censored share of the active pair on its own matched samples (badge + summary)
  pair_censor <- reactive(pair_censor_share(sel_long(), main_a(), sec_a()))

  sel_pair <- reactive({
    w <- wide_site(); req(main_a() %in% names(w), sec_a() %in% names(w))
    if (identical(main_a(), sec_a())) return(tibble(collectDate = as.Date(character()), x = numeric(), y = numeric()))
    tibble(collectDate = w$collectDate,
           x = suppressWarnings(as.numeric(w[[main_a()]])),
           y = suppressWarnings(as.numeric(w[[sec_a()]]))) |>
      filter(is.finite(x), is.finite(y))
  })

  # one Pearson correlation table per (site, main, range) — reused by the table and the predictor
  cor_base <- reactive({
    # collectDate is kept (non-numeric, never screened) to align bdl_site rows
    correlation_table(wide_site() |> select(-dplyr::any_of("site")),
                      main_a(), method = "pearson", min_n = 8, censor_map = CENSOR_MAP,
                      bdl_site = bdl_site(), site = input$site)
  }) |> bindCache(input$site, main_a(), dates_d())

  preset_match <- reactive({
    cur <- c(main_a(), sec_a())
    hit <- which(vapply(PRESETS, function(p) all(p == cur), logical(1)))
    if (length(hit)) names(PRESETS)[hit[1]] else NA_character_
  })

  armed_txt <- reactive({
    sp <- dates_d()
    paste0(input$site, " · ", format(sp[1], "%Y"), "–", format(sp[2], "%Y"), " · ",
           analyte_display(main_a()), " vs ", analyte_display(sec_a()))
  })
  output$armed     <- renderText(armed_txt())
  output$armed_top <- renderText(armed_txt())

  ## ---- Context band: current site + analytes + Change-site + Report -------
  # Replaces the old sidebar's "what am I looking at / how do I switch" role.
  # "Change site" returns to the Explore picker map; "Report" streams the PDF
  # site report (same content as the Data-tab download, via output$report_band).
  output$context_band <- renderUI({
    sm <- D$sites_meta[D$sites_meta$site == input$site, ]
    div(class = "context-band",
      div(class = "cb-site",
        bs_icon("geo-alt-fill"),
        tags$span(class = "cb-site-name", sm$siteName %||% input$site),
        tags$span(class = "cb-site-code", paste0(" (", input$site, ")"))),
      div(class = "cb-armed", bs_icon("crosshair"), " ", textOutput("armed_top", inline = TRUE)),
      tags$span(class = "cb-through", data_through_txt()),
      # a NEON note names this site: one chip, opening "How this site was sampled"
      if (any(sampling_notes_for(input$site)$site != "all"))
        actionLink("cb_note", tagList(bs_icon("journal-text"), "NEON note"), class = "cb-note",
                   title = "NEON logged a change that affects this site's record",
                   `aria-label` = "NEON note about this site's record"),
      div(class = "cb-actions",
        actionLink("changeSite", tagList(bs_icon("arrow-left-circle"), " Change site"),
                   class = "cb-change"),
        actionLink("resetFlagship", tagList(bs_icon("stars"), " Reset to flagship example"),
                   class = "cb-change", title = "Jump back to the Sycamore Creek showcase"),
        downloadLink("report_band", tagList(bs_icon("file-earmark-arrow-down"), " Report"),
                     class = "cb-report")),
      # clickable QC marker, only when this site/analyte owns an excluded extreme
      uiOutput("qc_chip_band", inline = TRUE))
  })
  # "How this site was sampled": one modal, reached from the footer of every
  # chart that depends on when and how the site was sampled, from the context
  # band's NEON-note chip, and from the About-this-site card (hs_site carries
  # that card's site code).
  for (hs_id in c("cb_note", "hs_compare", "hs_rel", "hs_cor", "hs_seasonal", "hs_pred", "hs_two"))
    local({ id <- hs_id; observeEvent(input[[id]], showModal(sampling_modal(input$site))) })
  observeEvent(input$hs_site, {
    s <- input$hs_site
    if (!is.null(s) && length(s) == 1 && s %in% D$sites_meta$site) showModal(sampling_modal(s))
  })

  # Overview scope line: THIS site's record (from sites_meta), then the network
  # total, so the per-site and network counts are never conflated.
  output$overview_scope <- renderUI({
    sm <- D$sites_meta[D$sites_meta$site == input$site, ]
    fmt <- function(x) format(if (length(x) && !is.na(x[1])) x[1] else 0, big.mark = ",")
    when <- function(x) if (length(x) && !is.na(x[1])) format(as.Date(x[1]), "%b %Y") else "unknown"
    tags$p(class = "scope-note", style = "font-size:.95rem; margin-bottom:.6rem",
      HTML(sprintf(paste0(
        "This record holds <b>%s</b> measurements of <b>%s</b> analytes on <b>%s</b> sampling dates ",
        "at %s (%s), %s to %s. The whole network holds <b>%s</b> measurements across <b>%s</b> aquatic sites."),
        fmt(sm$n_obs), fmt(sm$n_analytes), fmt(sm$n_dates),
        htmltools::htmlEscape(if (length(sm$siteName) && !is.na(sm$siteName[1])) sm$siteName[1] else input$site),
        htmltools::htmlEscape(input$site),
        when(sm$first), when(sm$last),
        fmt(D$built$n_obs), fmt(D$built$n_sites))))
  })

  # "Change site" -> re-show the picker splash (hide the main tabs), then nudge
  # the leaflet map to re-measure into the now-visible width so it never paints
  # half-width / grey tiles (the flagship kickMaps multi-frame resize fix).
  observeEvent(input$changeSite, {
    loaded(FALSE)                                  # stop persisting / advertising the view
    # a new history entry for the splash, so browser Back returns to the site
    updateQueryString("?", mode = "push")
    shinyjs::show("splash"); shinyjs::hide("mainTabsWrap")
    # kickMaps applies a render that landed while the splash was hidden
    session$sendCustomMessage("kickMaps", list())
  })

  ## ---- Plausibility audit: clickable chip + modal (no inline caveat text) ----
  # Relevant when the current site, or either selected analyte, owns an excluded
  # extreme — i.e. when a gate is actually affecting what the user is viewing.
  qc_relevant <- reactive({
    if (!nrow(EXCLUDED_EXTREMES)) return(EXCLUDED_EXTREMES[0, ])
    EXCLUDED_EXTREMES |>
      dplyr::filter(site == input$site | analyte %in% c(main_a(), sec_a()))
  })
  qc_pill_ui <- function(link_id) {
    rel <- qc_relevant()
    if (!nrow(rel)) {
      return(tags$span(class = "qc-pill qc-flag-info",
        title = "No value at this site or for these analytes was excluded by the plausibility gate",
        tagList(bs_icon("check-circle"), "No excluded values in this record")))
    }
    n <- nrow(rel)
    actionLink(link_id, class = "qc-pill qc-flag-warn",
      role = "button", tabindex = "0", `data-kbd-activate` = NA,
      title = "An implausible extreme was excluded from the fits, the seasonal trend, the predictor and the map. Click to audit",
      tagList(bs_icon("exclamation-triangle-fill"),
              sprintf("%d extreme value%s excluded", n, if (n > 1) "s" else "")))
  }
  qc_csv_header <- function(scope) {
    sprintf("# NEON Surface Water Chemistry %s | %s | built %s | data through %s | values above a per-analyte plausibility ceiling or outside the physical range, excluded from fits, the seasonal trend, the predictor and the map; the reported value is kept here",
            D$built$product %||% "DP1.20093.001", scope,
            substr(D$built$when %||% "", 1, 10), D$built$data_through %||% "unknown")
  }
  qc_csv_rows <- function(rel) {
    rel |> dplyr::mutate(collectDate = format(collectDate, "%Y-%m-%d"))
  }
  output$dl_qc_flag <- downloadHandler(
    filename = function() paste0("neon-water-", input$site, "-qc-excluded.csv"),
    content = function(file) {
      writeLines(qc_csv_header(sprintf("excluded values relevant to site %s or analytes %s, %s",
                                       input$site, main_a(), sec_a())), file)
      readr::write_excel_csv(qc_csv_rows(qc_relevant()), file, append = TRUE, col_names = TRUE)
    })
  output$dl_qc_report <- downloadHandler(
    filename = function() "neon-water-qc-report.csv",
    content = function(file) {
      writeLines(qc_csv_header(sprintf("every excluded value across the network (%d rows)",
                                       nrow(EXCLUDED_EXTREMES))), file)
      readr::write_excel_csv(qc_csv_rows(EXCLUDED_EXTREMES), file, append = TRUE, col_names = TRUE)
    })
  output$qc_chip      <- renderUI(qc_pill_ui("qc_audit"))
  output$qc_chip_band <- renderUI(qc_pill_ui("qc_audit_band"))
  qc_audit_modal <- function() {
    rel <- qc_relevant(); all_n <- nrow(EXCLUDED_EXTREMES)
    tbl <- rel |>
      dplyr::transmute(Site = site, Date = format(collectDate, "%Y-%m-%d"),
                       Analyte = display,
                       Value = paste0(signif(value, 4), ifelse(nzchar(pretty_unit(units, analyte)), paste0(" ", pretty_unit(units, analyte)), "")),
                       Why = reason,
                       Ceiling = ifelse(reason == "above the analyte ceiling",
                                        format(signif(ceiling, 4)), "n/a"))
    showModal(modalDialog(
      title = tagList(bs_icon("shield-check"), " Excluded extreme values"),
      easyClose = TRUE, size = "l",
      footer = tagList(
        downloadButton("dl_qc_flag", "Download these rows (CSV)", class = "btn-sm btn-outline-primary"),
        modalButton("Close")),
      tags$p(paste0("Rule: ", plausibility_rule_text(), ".")),
      tags$p("These rows are left out of every fit, the seasonal decomposition, the predictor, the map
              colours and search. They stay in this list and in the tidy CSV, flagged
              implausible_extreme, with the value NEON reported."),
      DT::datatable(tbl, rownames = FALSE,
                    options = list(dom = "t", pageLength = 25, ordering = FALSE)),
      if (all_n > nrow(rel)) tags$p(class = "scope-note",
        sprintf("Showing the %d relevant to your current site/analytes; %d total excluded across the dataset.",
                nrow(rel), all_n))))
  }
  observeEvent(input$qc_audit,      qc_audit_modal())
  observeEvent(input$qc_audit_band, qc_audit_modal())

  # caption under the summary strip: the exported card PNG names its own scope.
  # data-wc-site is what pincards.js reads for the neon-water-<SITE>-<facet>.png name.
  output$wc_card_caption <- renderUI({
    req(input$site)
    sm <- D$sites_meta[D$sites_meta$site == input$site, ]
    nm <- if (nrow(sm) && !is.na(sm$siteName[1])) sm$siteName[1] else input$site
    d <- suppressWarnings(as.Date(dates_d()))
    win <- if (length(d) == 2 && !anyNA(d)) paste(format(d[1], "%Y-%m-%d"), "to", format(d[2], "%Y-%m-%d")) else "full record"
    an <- paste(analyte_display(main_a() %||% ""), "and", analyte_display(sec_a() %||% ""))
    tags$span(`data-wc-site` = input$site,
      paste0(nm, " (", input$site, ") · ", an, " · ", win,
             " · Data through ", D$built$data_through %||% "unknown",
             " · NEON DP1.20093.001"))
  })

  output$preset_reason <- renderUI({
    pm <- preset_match(); if (is.na(pm)) return(NULL)
    div(class = "preset-reason", bs_icon("lightbulb"), " ", PRESET_REASON[[pm]])
  })

  output$ts_note <- renderUI({
    txt <- if (identical(input$ts_mode, "dual"))
      "Two independent y-axes (left = main, right = secondary, colour-matched). Lines tracking each other does not by itself imply correlation; test it on the Relationship tab."
    else
      "Each series is standardized to mean 0, SD 1 so you compare shape, not magnitude. Raw values are on the Data tab (or hover/tap a point)."
    div(class = "scope-note", style = "margin:.1rem 0 .4rem", txt)
  })

  ## ---- Summary strip (analyte sparklines + correlation + site) ----
  output$summary_strip <- renderUI({
    sl <- sel_long(); p <- sel_pair(); n <- nrow(p)
    A <- main_a(); B <- sec_a()
    ma <- sl |> filter(analyte == A) |> arrange(collectDate)
    sb <- sl |> filter(analyte == B) |> arrange(collectDate)
    unitA <- pretty_unit(ma$units[1] %||% NA, A); unitB <- pretty_unit(sb$units[1] %||% NA, B)
    # latest reported value (a below-detection sample with no value is counted, not shown)
    latest <- function(d, u) {
      v <- d$value[is.finite(d$value)]
      if (!length(v)) return("n/a")
      paste0(signif(tail(v, 1), 4), if (nzchar(u)) paste0(" ", u) else "")
    }
    # say when the latest value is from: the two analytes can be sampled on
    # different schedules, so "latest" alone can hide a years-old number
    n_txt <- function(d) {
      k <- sum(d$belowDetection %in% 1)
      when <- d$collectDate[is.finite(d$value)]
      paste0(if (length(when)) paste0("latest, ", format(max(when), "%b %Y"), " · ") else "",
             nrow(d), " samples", if (k > 0) paste0(" (", k, " below DL)") else "")
    }
    latestA <- latest(ma, unitA); latestB <- latest(sb, unitB)
    r <- if (n >= 8) suppressWarnings(stats::cor(p$x, p$y, method = "spearman")) else NA_real_
    # 95% interval on rho, on the lag-1 effective n (same rule as the correlation screen)
    po <- p[order(p$collectDate), , drop = FALSE]
    ci <- spearman_ci(r, n, effective_n(n, lag1_acf(po$x), lag1_acf(po$y)), min_n = 8)
    sm <- D$sites_meta[D$sites_meta$site == input$site, ]
    # paired samples on both sides of a method, detection-limit or site change:
    # the rho is greyed and the change named, as in the correlation screen
    eras <- if (!is.na(r)) era_breaks_crossed(input$site, c(A, B), p$collectDate) else character(0)
    r_theme <- if (is.na(r) || length(eras)) "secondary" else if (abs(r) >= 0.7) "success" else if (abs(r) >= 0.4) "warning" else "secondary"
    layout_columns(
      col_widths = breakpoints(xs = 6, lg = 3), fill = FALSE,
      # bslib collapses every grid to one column under 576px (!important);
      # keep the 12-column track so xs = 6 really sits two boxes per row on phones
      style = "grid-template-columns: repeat(12, minmax(0, 1fr)) !important;",
      value_box(analyte_display(A), latestA, n_txt(ma),
                showcase = spark(ma$collectDate[is.finite(ma$value)], ma$value[is.finite(ma$value)], "#6ee6f0"),
                showcase_layout = "bottom", theme = "primary"),
      value_box(analyte_display(B), latestB, n_txt(sb),
                showcase = spark(sb$collectDate[is.finite(sb$value)], sb$value[is.finite(sb$value)], "#f0c08a"),
                showcase_layout = "bottom", theme = "secondary"),
      div(class = "vb-door", role = "button", tabindex = "0",
          `aria-label` = "Open the Relationship tab for this analyte pair",
          onclick = "Shiny.setInputValue('goto_rel', Math.random(), {priority:'event'})",
          onkeydown = "if(event.key==='Enter'||event.key===' '){event.preventDefault();Shiny.setInputValue('goto_rel', Math.random(), {priority:'event'})}",
          value_box(tagList("Correlation · Spearman ρ ",
                            tags$span(onclick = "event.stopPropagation()", help_pop("spearman", "Spearman ρ"))),
                    ifelse(is.na(r), "n/a", sprintf("%.2f", r)),
                    tagList(
                      if (n > 0) paste0(if (is.finite(ci$lo)) sprintf("95%% CI %.2f to %.2f · ", ci$lo, ci$hi) else "",
                                        "n = ", n, " paired") else "select two analytes",
                      { pc <- pair_censor()
                        if (!is.na(r) && is.finite(pc$share) && pc$share >= 0.25)
                          tags$div(class = "small",
                            sprintf("%.0f%% of pairs below detection ", 100 * pc$share),
                            tags$span(onclick = "event.stopPropagation()",
                                      help_pop("censor", "Below-detection handling"))) },
                      if (length(eras)) tags$div(class = "small",
                        paste0(toupper(substr(era_span_text(eras), 1, 1)),
                               substring(era_span_text(eras), 2)))),
                    theme = r_theme)),
      value_box("Field site", input$site, sm$siteName %||% input$site, theme = "dark")
    )
  })
  observeEvent(input$goto_rel, nav_select("main_tabs", "Relationship"))
  observeEvent(input$goto_seasonal, nav_select("main_tabs", "Seasonal pattern"))

  ## ---- Pin-card payloads (www/pincards.js reads a point's customdata) ----
  # One escaped card per collection date: title "SITE · Mon DD, YYYY", one row
  # per plotted analyte (value + unit, replicates, below-detection state), and
  # the NEON release when the bundle records it. Returns a vector aligned to `dates`.
  pin_cards_by_date <- function(site, rows, dates) {
    if (!length(dates)) return(character(0))
    rows <- rows[!is.na(rows$collectDate), , drop = FALSE]
    ud <- sort(unique(as.Date(dates)))
    cards <- vapply(seq_along(ud), function(i) {
      r <- rows[rows$collectDate == ud[i], , drop = FALSE]
      vals <- vapply(seq_len(nrow(r)), function(j) {
        u <- pretty_unit(r$units[j], r$analyte[j])
        v <- if (is.finite(r$value[j])) paste0(signif(r$value[j], 4), if (nzchar(u)) paste0(" ", u) else "")
             else "no value reported"
        nr <- r$n_reps[j]
        part <- "partialBelow" %in% names(r) && r$partialBelow[j] %in% 1
        reps <- if (is.finite(nr) && nr > 1)
          paste0(" · ", if (part) "mean of the detected replicates, of " else "mean of ", nr,
                 " replicates") else ""
        st <- if (r$belowDetection[j] %in% 1) " · below detection"
              else if (part) " · partly below detection"
              else ""
        paste0(v, reps, st)
      }, character(1))
      out <- setNames(vals, analyte_display(r$analyte))
      rel <- if ("release" %in% names(r)) unique(stats::na.omit(r$release)) else character(0)
      if (length(rel)) out <- c(out, `NEON release` = paste(rel, collapse = ", "))
      pin_card_html(paste0(site, " · ", format(ud[i], "%b %d, %Y")), out)
    }, character(1))
    unname(cards[match(as.Date(dates), ud)])
  }
  # Bottom-of-panel ticks for below-detection samples NEON reported with no
  # value (post-2022 blank-concentration non-detects): counted, never a value.
  nd_rug <- function(p, nd, y_at, yaxis = "y", showlegend = TRUE, who = NULL) {
    if (is.null(nd) || !nrow(nd)) return(p)
    who <- who %||% analyte_display(nd$analyte)
    add_trace(p, data = nd, x = ~collectDate, y = rep(y_at, nrow(nd)), yaxis = yaxis,
              inherit = FALSE, type = "scatter", mode = "markers",
              name = "below detection, no value reported",
              legendgroup = "nd_rug", showlegend = showlegend,
              marker = list(symbol = "line-ns-open", size = 11, color = "#8a949c", line = list(width = 1.6)),
              text = paste0(who, ": below detection, no value reported"),
              hovertemplate = "%{x|%b %d, %Y}<br>%{text}<extra></extra>")
  }
  # y position just under the lowest plotted value
  rug_y <- function(v) {
    v <- v[is.finite(v)]; if (!length(v)) return(0)
    lo <- min(v); span <- diff(range(v)); if (!is.finite(span) || span == 0) span <- max(abs(lo), 1)
    lo - 0.06 * span
  }
  bdl_note <- function(k) if (k > 0) paste0(" (", k, " below DL)") else ""

  ## ---- Compare: time series ----
  output$ts <- renderPlotly({ safe_plotly({
    df <- sel_long()
    if (!nrow(df)) return(plotly_message("No matched samples in this window. Try 'Use full record' on the Explore tab.", mode()))
    A <- main_a(); B <- sec_a()
    unitA <- df$units[df$analyte == A][1]; unitB <- df$units[df$analyte == B][1]
    # one card per date (both analytes on it); NA-valued non-detects become the rug
    df$card <- pin_cards_by_date(input$site, df, df$collectDate)
    nd <- df |> filter(!is.finite(value), belowDetection %in% 1)
    # on a phone the legend wraps to four lines; above the plot it covered the
    # top of the data and the change labels, so it goes under the axis there
    leg <- if (isTRUE(narrow())) {
      list(orientation = "h", x = 0, y = -0.12, yanchor = "top")
    } else list(orientation = "h", x = 0, y = 1.1)

    if (identical(input$ts_mode, "dual")) {
      # break_at_gaps: the connecting line stops at a sampling gap (SAMPLING_NOTES)
      dA <- df |> filter(analyte == A, is.finite(value)) |> arrange(collectDate) |>
        break_at_gaps(input$site, A)
      dB <- df |> filter(analyte == B, is.finite(value)) |> arrange(collectDate) |>
        break_at_gaps(input$site, B)
      sym <- function(d) ifelse(d$belowDetection %in% 1, "circle-open", "circle")
      p <- plot_ly() |>
        add_trace(data = dA, x = ~collectDate, y = ~value, type = "scatter", mode = "markers+lines",
                  name = analyte_display(A), line = list(color = COL$main, width = 2),
                  marker = list(color = COL$main, size = 7, symbol = sym(dA)), customdata = ~card,
                  hovertemplate = paste0("<b>", analyte_display(A), "</b><br>%{x|%b %d, %Y}<br>%{y:.4g} ",
                                         pretty_unit(unitA, A), "<extra></extra>")) |>
        add_trace(data = dB, x = ~collectDate, y = ~value, yaxis = "y2", type = "scatter", mode = "markers+lines",
                  name = analyte_display(B), line = list(color = COL$secondary, width = 2),
                  marker = list(color = COL$secondary, size = 7, symbol = sym(dB)), customdata = ~card,
                  hovertemplate = paste0("<b>", analyte_display(B), "</b><br>%{x|%b %d, %Y}<br>%{y:.4g} ",
                                         pretty_unit(unitB, B), "<extra></extra>"))
      p <- nd_rug(p, nd |> filter(analyte == A), rug_y(dA$value[is.finite(dA$value)]))
      p <- nd_rug(p, nd |> filter(analyte == B), rug_y(dB$value[is.finite(dB$value)]), yaxis = "y2",
                  showlegend = !any(nd$analyte == A))
      p <- p |>
        layout(
          hovermode = "x unified",
          xaxis = list(title = "", type = "date", showspikes = TRUE, spikemode = "across",
                       spikethickness = 1, spikecolor = "#9aa7b0", spikedash = "dot"),
          yaxis  = list(title = list(text = axis_title(A, unitA), font = list(color = COL$main)),
                        tickfont = list(color = COL$main)),
          yaxis2 = list(title = list(text = axis_title(B, unitB), font = list(color = COL$secondary)),
                        tickfont = list(color = COL$secondary), overlaying = "y", side = "right", showgrid = FALSE),
          legend = leg, margin = list(t = 34, r = 72, b = 40))
    } else {
      df2 <- df |> group_by(analyte) |> arrange(collectDate) |>
        mutate(sd_ = sd(value, na.rm = TRUE), mu_ = mean(value, na.rm = TRUE),
               z = ifelse(is.finite(sd_) & sd_ > 0, (value - mu_) / sd_, 0),
               role = ifelse(analyte == A, "Main", "Secondary"),
               disp = analyte_display(analyte), below = belowDetection == 1) |> ungroup()
      pal <- c(Main = COL$main, Secondary = COL$secondary)
      p <- plot_ly()
      for (rl in c("Main", "Secondary")) {
        dd <- df2 |> filter(role == rl, is.finite(value))
        if (!nrow(dd)) next
        dd <- break_at_gaps(dd, input$site, dd$analyte[1], y = "z")
        p <- add_trace(p, data = dd, x = ~collectDate, y = ~z, type = "scatter", mode = "markers+lines",
                       name = dd$disp[1], legendgroup = rl,
                       line = list(color = pal[[rl]], width = 2),
                       marker = list(color = pal[[rl]], size = 7, line = list(color = "rgba(255,255,255,.8)", width = 1)),
                       customdata = ~card,
                       hovertemplate = ~paste0("<b>", disp, "</b><br>%{x|%b %d, %Y}<br>value: ",
                                               signif(value, 4), " ", pretty_unit(units, analyte),
                                               ifelse(n_reps > 1, paste0(" (", n_reps, "-rep mean)"), ""),
                                               "<br>z: %{y:.2f}<extra></extra>"))
      }
      bd <- df2 |> filter(below, is.finite(value), is.finite(z))
      if (nrow(bd)) p <- add_trace(p, data = bd, x = ~collectDate, y = ~z, type = "scatter", mode = "markers",
        name = "below detection", marker = list(symbol = "circle-open", size = 10, color = "#444", line = list(width = 1.5)),
        customdata = ~card, hovertemplate = "below detection limit<extra></extra>")
      p <- nd_rug(p, nd, rug_y(df2$z))
      p <- p |> layout(
        hovermode = "x unified",
        yaxis = list(title = "Standardized value (z-score)", zeroline = TRUE),
        xaxis = list(title = "", type = "date"),
        legend = leg, margin = list(t = 34, b = 40))
    }
    # method, detection-limit and site changes, sampling gaps and NEON's
    # provisional months, for this site and both analytes (SAMPLING_NOTES)
    p <- add_time_context(p, c(A, B), min(df$collectDate), max(df$collectDate), D$built,
                          site = input$site, narrow = narrow())
    p |> plotly_theme(mode(), narrow()) |> plotly_clean(paste0(input$site, "_", A, "_vs_", B, "_timeseries"))
  }, mode()) })

  output$ts_footer <- renderText({
    df <- sel_long(); sp <- dates_d()
    sm <- D$sites_meta[D$sites_meta$site == input$site, ]
    paste0(sm$siteName %||% input$site, " · ", nrow(df), " samples",
           bdl_note(sum(df$belowDetection %in% 1)), " · ",
           format(sp[1], "%b %Y"), "–", format(sp[2], "%b %Y"), " · source: NEON DP1.20093.001")
  })

  ## ---- Relationship ----
  output$reg <- renderPlotly({ safe_plotly({
    df <- sel_pair()
    if (nrow(df) < 3) return(plotly_message(
      sprintf("Not enough shared dates to fit a line (n = %d; need ≥ 3).", nrow(df)), mode()))
    df <- df |> mutate(season = season_of(collectDate), year = year(collectDate))
    df$card <- pin_cards_by_date(input$site, sel_long(), df$collectDate)
    A <- main_a(); B <- sec_a()
    w <- wide_site(); unitA <- D$analyte_meta$units[D$analyte_meta$analyte == A][1]
    unitB <- D$analyte_meta$units[D$analyte_meta$analyte == B][1]
    f <- fit_lm(df)
    sub <- sprintf("OLS · R² = %.3f · p %s · n = %d", f$r2,
                   ifelse(f$p < .001, "< 0.001", paste0("= ", signif(f$p, 2))), f$n)
    pp <- ggplot(df, aes(x, y)) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = COL$main, fill = COL$main,
                  alpha = .15, linewidth = .9) +
      geom_point(aes(fill = season, customdata = card,
                     text = paste0(format(collectDate, "%b %d, %Y"), "<br>",
                                   analyte_display(A), ": ", signif(x, 4), "<br>",
                                   analyte_display(B), ": ", signif(y, 4), "<br>", season, " ", year)),
                 shape = 21, size = 2.7, stroke = .3, color = "white", alpha = .9) +
      scale_fill_manual(values = SEASON_PAL, name = NULL) +
      labs(x = axis_title(A, unitA), y = axis_title(B, unitB),
           title = paste0(analyte_display(B), " vs ", analyte_display(A)), subtitle = sub) +
      theme_neon()
    # on a phone the x-axis title wraps to two lines: drop the legend below it
    ggplotly(pp, tooltip = "text") |> layout(legend = list(orientation = "h", y = if (narrow()) -0.39 else -0.25)) |>
      plotly_theme(mode(), narrow()) |> plotly_clean(paste0(input$site, "_", A, "_vs_", B, "_regression"))
  }, mode()) })

  output$reg_stats <- renderUI({
    df <- sel_pair()
    if (nrow(df) < 3) return(div(class = "text-muted p-3",
      sprintf("This pair has %d matched samples; the relationship view needs at least 3.", nrow(df))))
    f <- fit_lm(df)
    ac <- f$lag1_acf
    ac_flag <- if (is.na(ac)) "n/a" else if (abs(ac) >= 0.5) "high" else if (abs(ac) >= 0.25) "moderate" else "low"
    r2_theme <- if (f$r2 >= 0.7) "success" else if (f$r2 >= 0.4) "warning" else "secondary"
    tagList(
      layout_columns(col_widths = 6, fill = FALSE,
        value_box(tagList("R² ", help_pop("r2", "R-squared")), sprintf("%.3f", f$r2), "variance explained", theme = r2_theme),
        value_box("Adjusted R²", sprintf("%.3f", f$adj_r2), "penalized for predictors", theme = "secondary"),
        value_box("Slope", sprintf("%.3g", f$slope), sprintf("± %.2g (SE)", f$slope_se), theme = "secondary"),
        value_box(tagList("n ", help_pop("n", "Sample size")), f$n, "paired samples", theme = "primary")),
      div(class = "px-2 pb-2",
        tags$p(HTML(sprintf("<b>p-value (slope):</b> %s ",
                            ifelse(f$p < .001, "&lt; 0.001", signif(f$p, 3)))), help_pop("pval", "p-value")),
        tags$p(HTML(sprintf("<b>Temporal autocorrelation (lag-1):</b> %s (%s). %s",
                            ifelse(is.na(ac), "n/a", sprintf("%.2f", ac)), ac_flag,
                            "High values mean the p-value above is optimistic.")))),
      # clickable censoring badge — only when THIS pair, on its own matched samples
      # at this site/window, is >= 25% below detection (either member); one short
      # clause naming the censored analyte(s) + a (?) to the existing explanation
      { note <- pair_censor_note(pair_censor(), main_a(), sec_a())
        if (!is.null(note)) div(class = "px-2 pb-2 scope-note",
          bs_icon("exclamation-triangle"), paste0(" ", note, " "),
          help_pop("censor", "Below-detection handling")) },
      # paired samples on both sides of a method, detection-limit or site change
      { eras <- era_breaks_crossed(input$site, c(main_a(), sec_a()), df$collectDate)
        if (length(eras)) div(class = "px-2 pb-2 scope-note",
          bs_icon("exclamation-triangle"),
          paste0(" This pair ", era_span_text(eras),
                 ", so the fit mixes samples from both sides of it; exploratory only.")) }
    )
  })

  ## ---- Correlations ----
  cor_tbl <- reactive({
    # the field/lab twin of the main analyte is the same quantity by another
    # method, not a relationship: leave it out of the screen (and its BH set).
    # TWIN is defined with the Predictor below; reactives run after the server body.
    twin <- unname(TWIN[main_a()]) %|na|% ""
    correlation_table(wide_site() |> select(-dplyr::any_of(c("site", twin))),
                      main_a(), method = input$cor_method, min_n = 8, censor_map = CENSOR_MAP,
                      bdl_site = bdl_site(), site = input$site)
  }) |> bindCache(input$site, main_a(), input$cor_method, dates_d())

  output$cor_lolli <- renderPlotly({ safe_plotly({
    ct <- cor_tbl()
    if (is.null(ct) || !nrow(ct)) return(plotly_message("No co-sampled analytes in this window.", mode()))
    # top 18 by |coef| keeps the labels legible; the full set is in the table below
    # teal = reliable and within one era; grey = low n, censored, or spanning a
    # method, detection-limit or site change (the Predictor still reads `reliable`)
    ct <- head(ct, 18) |> mutate(display = factor(display, levels = rev(display)),
                                 shown_ok = reliable & !spans_era)
    pp <- ggplot(ct, aes(x = coef, y = display)) +
      geom_vline(xintercept = 0, color = "rgba(0,0,0,.3)") +
      geom_segment(aes(x = 0, xend = coef, yend = display, color = shown_ok), linewidth = .9) +
      geom_point(aes(color = shown_ok, text = paste0(display, "<br>", input$cor_method, " = ", signif(coef, 3),
                     "<br>n = ", n,
                     ifelse(heavy_censor, sprintf("<br>⚠ %.0f%% below detection, exploratory only", 100 * pct_below), ""),
                     ifelse(n < 8, "<br>⚠ low n, interpret with care", ""),
                     ifelse(spans_era, paste0("<br>⚠ ", era, ", exploratory only"), ""))), size = 3.2) +
      scale_color_manual(values = c(`TRUE` = COL$main, `FALSE` = "#BBBBBB")) +
      # a phone's narrow plot area fits three ticks without overlap
      scale_x_continuous(limits = c(-1, 1), breaks = if (isTRUE(narrow())) c(-1, 0, 1) else seq(-1, 1, .5)) +
      # an axis title centres on the plot area, which the analyte names push far
      # right on a phone: there the label becomes the (left-anchored) title
      { xlab <- paste0(tools::toTitleCase(input$cor_method), " correlation with ", analyte_display(main_a()))
        if (isTRUE(narrow())) labs(x = NULL, y = NULL, title = xlab) else labs(x = xlab, y = NULL) } +
      theme_neon() + theme(legend.position = "none", axis.text.y = element_text(size = 10.5))
    ggplotly(pp, tooltip = "text") |> layout(margin = list(l = 10)) |>
      plotly_theme(mode(), narrow()) |> plotly_clean(paste0(input$site, "_correlations"))
  }, mode()) })

  output$cor_table <- renderDT({
    ct <- cor_tbl()
    if (is.null(ct) || !nrow(ct))
      return(datatable(data.frame(Note = "No co-sampled analytes in this window. Widen the date range."),
                       rownames = FALSE, options = list(dom = "t")))
    fmtp <- function(p) ifelse(is.na(p), "n/a", ifelse(p < 1e-4, "<0.0001", formatC(p, format = "g", digits = 2)))
    fmtbdl <- function(x) ifelse(is.na(x) | x < 0.005, "n/a", sprintf("%.0f%%", 100 * x))
    fmtrho <- function(r, lo, hi) ifelse(is.finite(lo) & is.finite(hi),
                                         sprintf("%.2f [%.2f, %.2f]", r, lo, hi), sprintf("%.2f", r))
    show <- ct |> transmute(Analyte = display, n,
                            `Spearman ρ [95% CI]` = fmtrho(spearman, rho_lo, rho_hi), `p (ρ)` = fmtp(p_spearman),
                            `Pearson r` = round(pearson, 3),  `p (r)` = fmtp(p_pearson),
                            BDL = fmtbdl(pct_below),
                            Reading = ifelse(ties, paste0(flag, " †"), flag),
                            .grey = !reliable | spans_era)   # hidden: greys the row
    # Optional multiple-comparison + autocorrelation columns (review finding #6):
    # BH false-discovery q on the active method's p, and an effective-n-adjusted p
    # where both series' lag-1 ACFs share a sign (a dash where no adjustment applies).
    cap_extra <- ""
    if (isTRUE(input$cor_bh)) {
      show$`BH q` <- fmtp(ct$q_bh)
      show$`p (n_eff)` <- ifelse(is.na(ct$p_eff), "n/a", fmtp(ct$p_eff))
      cap_extra <- " <b>BH q</b> = Benjamini-Hochberg false-discovery-adjusted p across these analytes. <b>p (n_eff)</b> = p re-tested on the effective n, n × (1 − r<sub>x</sub>r<sub>y</sub>) / (1 + r<sub>x</sub>r<sub>y</sub>) from the two lag-1 autocorrelations (shown where they share a sign)."
    }
    j_grey <- which(names(show) == ".grey") - 1L
    datatable(show, rownames = FALSE,
              options = list(pageLength = 8, dom = "tip",
                             columnDefs = list(list(visible = FALSE, targets = j_grey))),
              caption = htmltools::tags$caption(style = "caption-side:top",
                htmltools::HTML(paste0("Each p-value pairs with the coefficient in the same colour group. † = tied ranks, Spearman p is approximate. Brackets = 95% interval on ρ (Fisher z, on the effective n where the series are autocorrelated). <b>BDL</b> = % below detection; rows 25% or more are exploratory only. Greyed rows: under 8 pairs, 25% or more below detection, or paired samples on both sides of a method, detection-limit or site change (<i>spans the …</i>), where a step in both series makes a correlation of its own; set the date window to one side of the change to read each era. The field/lab twin of the main analyte is left out.", cap_extra)))) |>
      formatStyle(".grey", target = "row", opacity = styleEqual(c(TRUE, FALSE), c("0.55", "1"))) |>
      formatStyle("Reading", target = "cell",
                  backgroundColor = styleEqual(
                    c("strong +", "strong −", "moderate", "strong + †", "strong − †", "moderate †"),
                    c("#dff0e8", "#fde7e3", "#fdf3e0", "#dff0e8", "#fde7e3", "#fdf3e0")))
  })

  ## ---- Seasonal: climatology + STL ----
  main_monthly <- reactive({
    d <- dates_d()
    D$swc_long |> filter(site == input$site, analyte == main_a(),
                         collectDate >= d[1], collectDate <= d[2], !implausible)
  })

  output$clim <- renderPlotly({ safe_plotly({
    raw <- main_monthly()
    # counts disclose every sample (incl. blank-value non-detects); only finite
    # values are plotted
    n_all <- nrow(raw); k_bdl <- sum(raw$belowDetection == 1, na.rm = TRUE)
    df <- raw |> filter(is.finite(value))
    if (nrow(df) < 6) return(plotly_message("Not enough samples for a monthly climatology.", mode()))
    df <- df |> mutate(month = month(collectDate, label = TRUE), year = year(collectDate)) |>
      add_count(month, name = "n_month")
    unit <- df$units[1]
    pp <- ggplot(df, aes(month, value)) +
      geom_boxplot(outlier.shape = NA, fill = COL$main, alpha = .18, color = COL$main, linewidth = .5) +
      geom_jitter(aes(text = paste0(format(collectDate, "%b %Y"), "<br>", signif(value, 4), " ",
                                    pretty_unit(units, analyte), "<br>", month, ": n = ", n_month)),
                  width = .15, height = 0, size = 1.8, color = COL$main, alpha = .55) +
      labs(x = NULL, y = axis_title(main_a(), unit),
           title = paste0("Monthly climatology · ", analyte_display(main_a()),
                          " · n = ", n_all, if (k_bdl > 0) paste0(" (", k_bdl, " below DL)") else "")) +
      theme_neon()
    # half-width card: wrap the title (its n disclosure) sooner than the default
    ggplotly(pp, tooltip = "text") |> plotly_theme(mode(), narrow(), title_width = 56) |>
      plotly_clean(paste0(input$site, "_climatology"))
  }, mode()) })

  output$stl <- renderPlotly({ safe_plotly({
    df <- main_monthly()
    # an all-non-detect month (blank values) is NA, not NaN; any_bdl marks months
    # holding a below-detection sample (drawn as hollow markers)
    ms <- df |> mutate(ym = floor_date(collectDate, "month")) |>
      group_by(ym) |>
      summarise(v = { mv <- mean(value, na.rm = TRUE); if (is.nan(mv)) NA_real_ else mv },
                any_bdl = any(belowDetection == 1, na.rm = TRUE), .groups = "drop") |>
      filter(!is.na(v)) |> arrange(ym)
    n_all <- nrow(df); k_bdl <- sum(df$belowDetection == 1, na.rm = TRUE)
    mixes_dl <- bdl_mixes_eras(df$collectDate, df$belowDetection)
    # era breaks (SAMPLING_NOTES) with samples on both sides in this window
    eras <- era_breaks_crossed(input$site, main_a(),
                               df$collectDate[is.finite(df$value) | df$belowDetection %in% 1])
    if (nrow(ms) < 24 || as.numeric(diff(range(ms$ym))) < 365 * 2)
      return(plotly_message("Need ≥ 24 months across ≥ 2 years for an STL decomposition.\nWiden the date range.", mode()))
    full <- tibble(ym = seq(min(ms$ym), max(ms$ym), by = "month")) |> left_join(ms, by = "ym")
    v <- full$v
    # Guard: refuse only when interpolation would dominate (a gap longer than a full
    # seasonal cycle, or under ~45% real). Otherwise show it and disclose the count in
    # the title — the disclosure, not a hard block, is the honesty lever (Quinn/Don/Aaron).
    n_real <- sum(!is.na(v)); n_tot <- length(v); n_fill <- n_tot - n_real
    gap_runs <- rle(is.na(v)); max_gap <- if (any(gap_runs$values)) max(gap_runs$lengths[gap_runs$values]) else 0
    if (n_real / n_tot < 0.45 || max_gap > 12)
      return(plotly_message(sprintf(
        "Too sparse for a seasonal decomposition\n(%d of %d months sampled; longest gap %d months).\nWiden the range or pick a better-sampled analyte.",
        n_real, n_tot, max_gap), mode()))
    # linear-interpolate interior gaps; carry ends
    idx <- which(!is.na(v))
    if (length(idx) >= 2) v <- approx(idx, v[idx], xout = seq_along(v), rule = 2)$y
    tsv <- ts(v, frequency = 12, start = c(year(min(full$ym)), month(min(full$ym))))
    dec <- stats::stl(tsv, s.window = "periodic", robust = TRUE)
    cmp <- as.data.frame(dec$time.series)
    out <- tibble(ym = full$ym, observed = full$v, any_bdl = full$any_bdl %in% TRUE,
                  trend = cmp$trend, seasonal = cmp$seasonal, remainder = cmp$remainder)
    unit <- pretty_unit(df$units[1], main_a())
    # the disclosure line, wrapped to the card so no clause is cut off (a phone
    # gets one or two clauses per line)
    cap <- wrap_plotly_label(paste(c(
      sprintf("%d of %d months real", n_real, n_tot),
      sprintf("%d interpolated before decomposition", n_fill),
      paste0("n = ", n_all, if (k_bdl > 0) paste0(" (", k_bdl, " below DL)") else ""),
      if (length(eras)) paste0("spans the ", paste(eras, collapse = ", the ")),
      if (mixes_dl) "trend partly tracks the detection limit"), collapse = " · "),
      if (isTRUE(narrow())) 44 else 92)
    ytitle <- list(text = axis_title(main_a(), df$units[1]))
    if (isTRUE(narrow())) ytitle <- list(text = wrap_plotly_label(ytitle$text, 30)$text, font = list(size = 13))
    p1 <- plot_ly(out, x = ~ym) |>
      add_trace(data = out |> filter(!any_bdl), y = ~observed, type = "scatter", mode = "markers",
                name = "observed", marker = list(color = "rgba(120,130,140,.6)", size = 5),
                hovertemplate = paste0("%{x|%b %Y}<br>%{y:.3g} ", unit, "<extra></extra>"))
    if (any(out$any_bdl))
      p1 <- p1 |> add_trace(data = out |> filter(any_bdl), y = ~observed, type = "scatter", mode = "markers",
                name = "month with a below-DL sample",
                marker = list(color = "rgba(120,130,140,.85)", size = 6, symbol = "circle-open"),
                hovertemplate = paste0("%{x|%b %Y}<br>%{y:.3g} ", unit, " (incl. below-DL)<extra></extra>"))
    p1 <- p1 |>
      add_trace(data = out, y = ~trend, type = "scatter", mode = "lines", name = "trend",
                line = list(color = if (mixes_dl) "#8a949c" else COL$main, width = 3),
                hovertemplate = "trend %{y:.3g}<extra></extra>") |>
      add_trace(data = out, y = ~(trend + seasonal), type = "scatter", mode = "lines", name = "trend + seasonal",
                line = list(color = COL$secondary, width = 1.4, dash = "dot"), opacity = .8,
                hovertemplate = "%{y:.3g}<extra></extra>") |>
      # the caption's size lives on title.font (not an inline span) so plotly can
      # measure its lines; on a touch screen it starts below the modebar
      layout(yaxis = list(title = ytitle),
             xaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.18, x = 0),
             margin = list(t = (if (isTRUE(narrow())) 44 else 16) + 15 * cap$lines + 8, b = 64),
             title = list(text = cap$text, font = list(size = 11.5, color = "#9aa4ad"),
                          xref = "container", x = 0, xanchor = "left", pad = list(l = 10, t = if (isTRUE(narrow())) 44 else 16),
                          yref = "container", y = 1, yanchor = "top"))
    if (nrow(df)) p1 <- add_time_context(p1, main_a(), min(df$collectDate), max(df$collectDate), D$built,
                                         site = input$site, narrow = narrow())
    p1 |> plotly_theme(mode(), narrow()) |> plotly_clean(paste0(input$site, "_STL"))
  }, mode()) })

  ## ---- This site's climate driver (R/climate.R, data/annual_signals.rds) ----
  # The driver comes from the site's setting through the stated table
  # (data/driver_priors.csv), never from a search for the best correlation. The
  # response is the feed's yearly value with thin water years left out; the
  # weather is the site's own Daymet pixel. The card is light: the setting, the
  # driver, the caveat and, where the layer returns one, the pixel caveat.
  drv_offered <- reactive({
    s <- input$site
    if (is.null(CLIM) || is.null(s) || !nzchar(s)) character(0) else drv_responses(CLIM, s)
  })
  drv_resp <- reactiveVal(NULL)
  # A new site, or a new main analyte, opens the card on its default response.
  # It runs before the outputs (priority above 0): the card and its scatter read
  # drv_resp() and input$site, so after them it would invalidate both again in
  # the flush they had just run in, the pattern Shiny's browser refused on a
  # phone with dates_owner().
  observeEvent(list(input$site, main_a()), {
    off <- drv_offered()
    def <- drv_default_response(off, main_a())
    drv_resp(def)
    if (length(off) > 1L) updateRadioButtons(session, "drv_resp", selected = def)
  }, ignoreNULL = FALSE, priority = 100)
  observeEvent(input$drv_resp, {
    if (isTRUE(input$drv_resp %in% drv_offered())) drv_resp(input$drv_resp)
  })
  drv_state <- reactive({
    s <- input$site; r <- drv_resp()
    if (is.null(CLIM) || is.null(s) || is.null(r) || !r %in% drv_offered()) return(NULL)
    t <- drv_test(CLIM, CLIM_FEED, s, r)
    if (is.null(t)) return(NULL)
    list(site = s, response = r, test = t, lines = drv_lines(t, r))
  })

  output$drv_switch <- renderUI({
    off <- drv_offered()
    if (!length(off)) return(NULL)
    short <- vapply(off, function(r) DRV_WORDS[[r]][["short"]], character(1))
    if (length(off) == 1L)
      return(tags$span(class = "drv-scope", title = DRV_WORDS[[off]][["noun"]], DRV_WORDS[[off]][["chip"]]))
    radioButtons("drv_resp", label = tags$span(class = "visually-hidden", "Yearly measurement on the card"),
                 choices = setNames(off, short), inline = TRUE,
                 selected = drv_default_response(off, isolate(main_a())))
  })

  output$drv_card <- renderUI({
    st <- drv_state()
    if (is.null(st) || is.null(st$lines))
      return(div(class = "drv-body", tags$p(class = "drv-line", "No climate card for this site.")))
    ln <- st$lines
    div(class = paste0("drv-body drv-tier-", ln$tier %||% "none"),
      tags$p(class = "drv-line drv-setting", climate_nbsp(ln$setting)),
      if (!is.null(ln$driver)) tags$p(class = "drv-line drv-driver", climate_nbsp(ln$driver)),
      if (!is.null(ln$caveat)) tags$p(class = "drv-line drv-caveat", climate_nbsp(ln$caveat)),
      if (!is.null(ln$note)) tags$p(class = "drv-line drv-caveat", climate_nbsp(ln$note)),
      if (!is.null(ln$pixel_caveat)) tags$p(class = "drv-line drv-pixel", climate_nbsp(ln$pixel_caveat)))
  })

  # every water year with a value, paired with the expected main driver
  drv_pairs_r <- reactive({
    st <- drv_state(); if (is.null(st)) return(NULL)
    drv_pairs(CLIM, CLIM_FEED, st$site, st$response, st$test)
  })

  output$drv_scatter <- renderPlotly({ safe_plotly({
    st <- drv_state(); cp <- drv_pairs_r()
    if (is.null(st) || is.null(cp)) return(plotly_message("No paired water years yet.", mode()))
    m <- cp$m; L <- cp$L; w <- DRV_WORDS[[st$response]]
    tested <- m[!m$thin, , drop = FALSE]
    m$pos <- label_positions(m$x, m$y)       # close points put their years on different sides
    m$tip <- ifelse(m$thin, paste0("<br>left out of the test: ", htmltools::htmlEscape(sub("\\.$", "", m$note))), "")
    hover <- paste0("Water year %{text}<br>", L$label, ": %{x:.0f} ", cp$unit,
                    "<br>", w[["plural"]], ": %{y:.3g} ", w[["unit"]], "%{customdata}<extra></extra>")
    p <- plot_ly()
    for (thin in c(FALSE, TRUE)) {
      d <- m[m$thin == thin, , drop = FALSE]
      if (!nrow(d)) next
      p <- add_trace(p, data = d, x = ~x, y = ~y, type = "scatter", mode = "markers+text",
                     text = ~response_year, textposition = ~pos, customdata = ~tip,
                     textfont = if (thin) list(size = 11, color = "#8a949c") else list(size = 11),
                     cliponaxis = FALSE,
                     marker = if (thin) list(size = 9, color = "rgba(0,0,0,0)", line = list(color = "#8a949c", width = 1.5))
                              else list(size = 9, color = COL$main),
                     name = if (thin) "water year left out" else "water year tested", hovertemplate = hover)
    }
    if (nrow(tested) >= 6 && is.finite(L$r)) {
      fit <- stats::lm(y ~ x, data = tested); xs <- range(tested$x)
      p <- add_lines(p, x = xs, y = as.numeric(stats::predict(fit, data.frame(x = xs))), inherit = FALSE,
                     line = list(color = "#8a97a8", dash = "dash", width = 1.5), hoverinfo = "skip",
                     name = "straight-line fit")
    }
    layout(p, showlegend = FALSE, margin = list(t = 18, r = 16),
           xaxis = list(title = sprintf("%s (%s)", L$label, cp$unit), zeroline = FALSE),
           yaxis = list(title = w[["axis"]], zeroline = FALSE)) |>
      plotly_theme(mode()) |>
      config(displayModeBar = FALSE)
  }, mode()) })

  observeEvent(input$drv_detail, {
    st <- drv_state(); if (is.null(st)) return()
    t <- st$test; ln <- st$lines; s <- st$site; w <- DRV_WORDS[[st$response]]
    pri <- clim_utf8(t$priors); lead <- pri[pri$tier == "lead", , drop = FALSE]
    why <- if (nrow(lead)) lead[1, ] else if (!is.null(t$none)) as.data.frame(clim_utf8(t$none), stringsAsFactors = FALSE) else NULL
    # a card with no stated driver: the detail repeats the card's own sentence on
    # what it waits for (the same sentence, built the same way from waiting_for)
    none_wait <- drv_none_wait(t)
    src <- if (!is.null(why) && nzchar(why$source_label %||% "")) {
      word <- if (identical(why$basis, "published study")) "Source: " else "Related: "
      lab <- htmltools::htmlEscape(why$source_label)
      HTML(paste0(word, if (nzchar(why$source_url %||% ""))
        sprintf("<a href='%s' target='_blank' rel='noopener'>%s</a>",
                htmltools::htmlEscape(why$source_url, attribute = TRUE), lab) else lab, "."))
    }
    between <- clim_utf8(t$setting$between)
    cp <- drv_pairs_r()
    n_tested <- if (!is.null(cp)) sum(!cp$m$thin) else 0L
    # where the driest (or smallest) and wettest drawn years sit in the pixel's record
    context <- if (!is.null(cp) && nrow(cp$m)) {
      pick <- unique(c(cp$m$year[which.min(cp$m$x)], cp$m$year[which.max(cp$m$x)]))
      words <- vapply(pick, function(yr)
        sprintf("water year %d, %s", yr, clim_utf8(climate_rank_words(CLIM, s, cp$L$driver, yr)) %||% ""), "")
      tags$p(class = "drv-modal-note", climate_nbsp(sprintf("%s at the sampling point: %s.", cp$L$label, paste(words, collapse = "; "))))
    }
    links <- clim_utf8(t$links)
    tested <- !is.null(links) && nrow(links) > 0L
    tab <- if (tested) {
      fmt_r <- function(r) ifelse(is.finite(r), sub("-", intToUtf8(0x2212), sprintf("%+.2f", r), fixed = TRUE), "")
      # as the card prints p (R/climate.R): three places under 0.1, two above
      fmt_p <- function(p) ifelse(!is.finite(p), "", ifelse(p < 0.001, "under 0.001",
                                  ifelse(p < 0.1, formatC(p, format = "f", digits = 3), formatC(p, format = "f", digits = 2))))
      role <- c(lead = "Expected main driver", second = "Second stated driver", explore = "Also tried")[links$role]
      tags$table(class = "table table-sm drv-table",
        tags$thead(tags$tr(tags$th("Driver"), tags$th("Role"), tags$th("Water years"), tags$th("r"),
                           tags$th("Corrected p"))),
        tags$tbody(lapply(seq_len(nrow(links)), function(i) tags$tr(
          tags$td(links$label[i]), tags$td(unname(role[i])), tags$td(links$n[i]),
          tags$td(if (links$n[i] >= 6) fmt_r(links$r[i]) else ""),
          tags$td(if (links$n[i] >= 6) fmt_p(links$p_adj[i]) else "")))))
    }
    # the water years the test left out, each with its reason (too few months,
    # mostly below detection, or an earlier design era), and notes on the ones
    # it kept; only where a driver is tested
    left_out <- if (tested) drv_year_notes(CLIM_FEED, s, st$response, left_out = TRUE) else character(0)
    noted <- if (tested) drv_year_notes(CLIM_FEED, s, st$response, left_out = FALSE) else character(0)
    year_list <- function(items) tags$ul(class = "drv-years", lapply(items, tags$li))
    wy_last <- CLIM$meta$years[2]
    px <- CLIM$pixel[CLIM$pixel$site == s, , drop = FALSE]
    showModal(modalDialog(
      title = HTML(sprintf("This site's climate driver <span class='si-code'>(%s)</span>", htmltools::htmlEscape(s))),
      easyClose = TRUE, size = "l", footer = modalButton("Close"),
      tags$p(tags$b(climate_nbsp(ln$setting)), if (length(between) == 1L && !is.na(between) && nzchar(between)) climate_nbsp(paste0(" ", between))),
      if (!is.null(why)) tags$p(tags$b(if (nrow(lead)) sprintf("Why this driver for yearly %s. ", w[["plural"]])
                                       else sprintf("Why no weather driver is stated for yearly %s. ", w[["plural"]])),
                                paste0(sub("\\.$", "", why$reason), ". "), src),
      if (nrow(lead) && nzchar(lead$waiting_for[1] %||% ""))
        tags$p(tags$b("What it waits for. "), paste0(toupper(substr(lead$waiting_for[1], 1, 1)),
                                                    sub("\\.$", "", substring(lead$waiting_for[1], 2)), ".")),
      if (!is.null(none_wait)) tags$p(class = "drv-none-wait", none_wait),
      if (!is.null(cp)) tagList(
        plotlyOutput("drv_scatter", height = "320px"),
        tags$p(class = "drv-modal-note",
          paste(c("Each point is one water year (October to September, named by the year it ends in) against the same water year's weather.",
                  if (any(cp$m$thin)) "Hollow points are water years left out of the test; the list below says why.",
                  if (n_tested < 6) sprintf("%d of 6 water years so far: no direction or correlation is drawn before six.", n_tested)
                  else "The dashed line is a straight-line fit to the filled points."), collapse = " ")),
        context),
      if (!is.null(tab)) tagList(
        tags$p(class = "drv-modal-note", tags$b("Every driver tried on this card. "),
               "Only the expected main driver can be called supported; a second driver can say no more than suggestive. ",
               "The corrected p counts every driver tried."),
        div(class = "drv-table-wrap", tab)),
      if (length(left_out)) tagList(
        tags$p(class = "drv-modal-note drv-list-head", tags$b("Water years left out of the test.")),
        year_list(left_out)),
      if (length(noted)) tagList(
        tags$p(class = "drv-modal-note drv-list-head", tags$b("Notes on water years in the test."),
               " They are tested with the rest."),
        year_list(noted)),
      tags$p(class = "drv-modal-note", tags$b("How the yearly number is made. "),
             sprintf(paste("Each water year's %s is the median of its monthly medians, so each sampled month counts once",
                           "and the extra samples NEON times to high flows do not outweigh the rest. %s"),
                     w[["plural"]], attr(CLIM_FEED, "thin_rule") %||% "")),
      tags$p(class = "drv-modal-note", tags$b("Where the weather comes from. "),
        HTML(sprintf(paste0("Seasonal rain and snow are from <a href='%s' target='_blank' rel='noopener'>Daymet v4 R1</a>, ",
                            "daily 1 km estimates for %d to %d at this site's sampling point%s, not across its catchment. ",
                            "Water years after %d wait for the weather record."),
                     htmltools::htmlEscape(CLIM$meta$doi, attribute = TRUE), CLIM$meta$years[1], wy_last,
                     if (nrow(px) && is.finite(px$pixel_elevation_m[1]))
                       sprintf(" (the pixel sits at %s m)", format(round(px$pixel_elevation_m[1]), big.mark = ",")) else "",
                     wy_last)))))
  })

  ## ---- Predictor ----
  # field/lab measurements of the same property — exclude as predictors (circular)
  TWIN <- c(specificConductanceField = "specificConductance",
            specificConductance = "specificConductanceField",
            dissolvedOxygenField = "dissolvedOxygen",
            dissolvedOxygen = "dissolvedOxygenField")
  pred_predictors <- reactive({
    ct <- cor_base()                                    # shared Pearson table (cached)
    if (is.null(ct) || !nrow(ct)) return(character(0))
    drop <- c(TWIN[[main_a()]] %||% "", "TSS - Dry Mass")  # exclude circular twin + gravimetric mass
    head(ct$code[ct$reliable & !(ct$code %in% drop)], 3)
  })

  output$pred_intro <- renderUI({
    preds <- pred_predictors()
    if (!length(preds)) return(div(class = "text-muted",
      "Not enough reliably co-correlated analytes at this site/range to build a predictor. Widen the date range or pick another main analyte."))
    div(tags$p(HTML(sprintf("Estimate <b>%s</b> from its %d best-correlated analytes:",
                            analyte_display(main_a()), length(preds)))),
        tags$ul(lapply(preds, function(p) tags$li(analyte_display(p)))))
  })

  output$pred_sliders <- renderUI({
    preds <- pred_predictors(); w <- wide_site(); req(length(preds) > 0)
    lapply(preds, function(p) {
      v <- suppressWarnings(as.numeric(w[[p]])); v <- v[is.finite(v)]
      if (!length(v)) return(NULL)
      # no tick grid: its last two labels collided ("36.238.56"); the ends and the value still show
      sliderInput(paste0("pred_", p), analyte_display(p), ticks = FALSE,
                  min = round(min(v), 3), max = round(max(v), 3), value = round(stats::median(v), 3))
    })
  })

  # Model + cross-validation depend on site / range / main analyte / predictors —
  # NOT on the sliders. Splitting it out means a slider drag no longer re-runs the
  # (reps × k = 50-fit) cross-validation; only the cheap predict() re-fires.
  pred_base <- reactive({
    preds <- pred_predictors(); w <- wide_site()
    if (!length(preds)) return(list(status = "none"))
    d <- w[, c(main_a(), preds), drop = FALSE]; names(d)[1] <- "target"
    d <- d[stats::complete.cases(d), , drop = FALSE]
    if (nrow(d) < (length(preds) + 5)) return(list(status = "few"))
    form <- stats::as.formula(paste0("target ~ ", paste(sprintf("`%s`", preds), collapse = " + ")))
    fit <- tryCatch(stats::glm(form, data = d), error = function(e) NULL)
    if (is.null(fit)) return(list(status = "fit"))
    obs <- suppressWarnings(as.numeric(w[[main_a()]])); obs <- obs[is.finite(obs)]
    list(status = "ok", fit = fit, preds = preds, cv = kfold_rmse(w, main_a(), preds),
         observed = obs,
         unit = pretty_unit(D$analyte_meta$units[D$analyte_meta$analyte == main_a()][1], main_a()))
  })

  # the only slider-dependent piece: the live point estimate
  pred_yhat <- reactive({
    b <- pred_base(); if (b$status != "ok") return(NA_real_)
    # a slider is NULL until its renderUI binds (and never exists for a predictor
    # with no finite values in the window): wait with NA instead of erroring
    vals <- lapply(b$preds, function(p) input[[paste0("pred_", p)]])
    ok <- vapply(vals, function(x) length(x) == 1 && is.numeric(x) && is.finite(x), logical(1))
    if (!all(ok)) return(NA_real_)
    newd <- as.data.frame(stats::setNames(vals, b$preds), check.names = FALSE)
    tryCatch(as.numeric(stats::predict(b$fit, newd)), error = function(e) NA_real_)
  })

  output$pred_out <- renderUI({
    b <- pred_base()
    if (b$status == "none") return(div(class = "text-muted p-2", "n/a"))
    if (b$status == "few")  return(div(class = "text-muted p-2",
      "Too few complete records to fit the model here. Widen the date range."))
    if (b$status == "fit")  return(div(class = "text-danger p-2", "Model could not be fit for this selection."))
    yhat  <- pred_yhat()
    skill <- if (is.na(b$cv$rmse) || is.na(b$cv$null_rmse) || b$cv$null_rmse == 0) NA else 1 - b$cv$rmse / b$cv$null_rmse
    tagList(
      value_box(paste0("Predicted ", analyte_display(main_a())),
                ifelse(is.na(yhat), "n/a", paste0(signif(yhat, 4), " ", b$unit)),
                "from the slider values", theme = "primary"),
      div(class = "px-2 pt-2 scope-note",
          HTML(sprintf("Cross-validated RMSE ≈ %s %s vs %s %s for a mean-only baseline (skill %s) on %d records. ",
                  ifelse(is.na(b$cv$rmse), "n/a", signif(b$cv$rmse, 3)), b$unit,
                  ifelse(is.na(b$cv$null_rmse), "n/a", signif(b$cv$null_rmse, 3)), b$unit,
                  ifelse(is.na(skill), "n/a", sprintf("%+.0f%%", 100 * skill)), b$cv$n)),
          help_pop("rmse", "RMSE & skill")))
  })

  # fills the Prediction card: where the slider-driven estimate lands within the
  # site's own observed distribution for the main analyte (typical vs extreme?)
  output$pred_ctx <- renderPlotly({ safe_plotly({
    b <- pred_base()
    if (b$status != "ok" || !length(b$observed))
      return(plotly_message("Pick a site and main analyte to see where the estimate lands.", mode()))
    yhat <- pred_yhat()
    pp <- ggplot(data.frame(value = b$observed), aes(value)) +
      geom_histogram(bins = 30, fill = COL$main, alpha = .30, color = COL$main, linewidth = .2) +
      labs(x = axis_title(main_a(), b$unit), y = "samples",
           title = paste0("Your estimate (dashed) vs observed ", analyte_display(main_a()))) +
      theme_neon()
    if (!is.na(yhat)) pp <- pp +
      geom_vline(xintercept = yhat, color = COL$secondary, linewidth = 1, linetype = "dashed")
    ggplotly(pp) |> plotly_theme(mode(), narrow()) |> plotly_clean(paste0(input$site, "_prediction_context"))
  }, mode()) })

  ## ---- Data table + downloads ----
  # tidy long slice of the current site/range (the analysis-ready export)
  long_slice <- reactive({
    d <- dates_d()
    D$swc_long |>
      filter(site == input$site, collectDate >= d[1], collectDate <= d[2]) |>
      # column order = scripts/build_swc_bundle.R LONG_EXPORT_KEEP (the codebook)
      transmute(site, collectDate, analyte, analyte_label = analyte_display(analyte),
                value, units, n_reps, value_sd, below_detection = belowDetection == 1,
                partial_below = partialBelow == 1,   # NA when the bundle does not record it
                implausible_extreme = implausible,   # kept in raw export, excluded from fits/maps
                lab_flag = labFlag, source, product = D$built$product,
                release = as.character(release)) |>
      arrange(collectDate, analyte)
  })

  output$data_table <- renderDT({
    w <- wide_site()
    if (!nrow(w))
      return(datatable(data.frame(Note = "No samples in this window. Widen the date range."),
                       rownames = FALSE, options = list(dom = "t")))
    keep <- c("collectDate", intersect(c(main_a(), sec_a()), names(w)),
              setdiff(names(w), c("site", "collectDate", main_a(), sec_a())))
    show <- w[, intersect(keep, names(w)), drop = FALSE] |> arrange(collectDate)
    # replicate means printed 15 digits (4.63966666666667): show at most six
    # significant digits; sorting and the downloads keep the full value
    num_cols <- unname(which(vapply(show, is.numeric, logical(1)))) - 1L
    datatable(show, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE, dom = "tip",
      columnDefs = list(list(targets = num_cols, render = JS(
        "function(d, type){ return (type === 'display' && d !== null && d !== '' && isFinite(d)) ? String(+(+d).toPrecision(6)) : d; }")))))
  })

  fn_base <- reactive({ sp <- dates_d(); paste0(input$site, "-SWC-", format(sp[1], "%Y"), "-", format(sp[2], "%Y")) })
  # legacy/format-change fraction of the exported site-window slice (~30% of the
  # record predates a NEON method/format standardization — a method boundary an
  # analyst comparing pre/post trends should be told about, in the export header).
  pct_legacy_slice <- function() {
    d <- dates_d()
    s <- D$swc_long |> filter(site == input$site, collectDate >= d[1], collectDate <= d[2])
    if (!nrow(s)) return(0)
    mean(grepl("formatChange|legacyData", s$labFlag), na.rm = TRUE)
  }
  # The header lines of every CSV export: provenance, then one "# sampling note"
  # line per SAMPLING_NOTES row dated inside this site's window (the method,
  # detection-limit and site changes and the gaps an analyst must split at).
  provenance <- function() {
    d <- dates_d()
    c(sprintf("# NEON Surface Water Chemistry %s | site %s | built %s | data through %s | values are replicate means (n_reps); below_detection = every replicate below the detection limit; partial_below = some replicates below, value is the mean of the detected ones; non-detects reported with a blank concentration carry value NA and below_detection TRUE | implausible_extreme: %s | %.0f%% of rows carry a legacy/formatChange method-standardization flag | %s",
              D$built$product, input$site, substr(D$built$when, 1, 10), D$built$data_through,
              plausibility_rule_text(), 100 * pct_legacy_slice(),
              paste(neon_citation_lines(D$built), collapse = " | ")),
      { nl <- sampling_note_lines(sampling_notes_for(input$site, from = d[1], to = d[2]))
        if (length(nl)) paste0("# sampling note | ", nl) else character(0) })
  }

  output$dl_long <- downloadHandler(
    filename = function() paste0(fn_base(), "-long.csv"),
    content = function(file) {
      writeLines(provenance(), file)
      readr::write_excel_csv(long_slice(), file, append = TRUE, col_names = TRUE)  # write_excel_csv => UTF-8 BOM, clean in Excel
    })
  output$dl_wide <- downloadHandler(
    filename = function() paste0(fn_base(), "-wide.csv"),
    content = function(file) {
      w <- wide_site()
      writeLines(provenance(), file)
      readr::write_excel_csv(w, file, append = TRUE, col_names = TRUE)
    })
  output$dl_dict <- downloadHandler(
    filename = function() "NEON-SWC-data-dictionary.csv",
    content = function(file) {
      # Reviewed units flow from the shared fail-closed runtime contract;
      # carry the below-detection fraction + the plausibility ceiling so the
      # exported codebook is self-describing (the FAIR codebook gap).
      dict <- ANALYTE_TBL |>
        left_join(D$analyte_meta |> select(code = analyte, units, n, n_sites, n_below, pct_below, source), by = "code") |>
        left_join(CEIL_TBL$global |> select(code = analyte, plausibility_ceiling = ceiling), by = "code") |>
        transmute(code, display, group, indicator, units, n_obs = n, n_sites,
                  n_below, pct_below = round(pct_below, 4), plausibility_ceiling = signif(plausibility_ceiling, 4),
                  source)
      # provenance header documents the below-detection convention + the gate
      writeLines(c(
        "# NEON Surface Water Chemistry data dictionary (DP1.20093.001)",
        "# Source: NEON DP1.20093.001, CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/); aggregated and derived by this app.",
        "# units = explicit reviewed target per analyte; registered legacy mismatches are excluded and numeric values are never silently rescaled",
        "# n_below / pct_below = count / fraction of below-detection samples; plausibility_ceiling = the pooled analyte ceiling, the larger of p99.9 and 50x the median (the exclusion rule below adds site ceilings and physical ranges)",
        paste0("# exclusion rule: ", plausibility_rule_text())),
        file)
      # write_csv (no BOM) for the appended block: write_excel_csv would emit a
      # second UTF-8 BOM mid-file, right before the header row, breaking strict CSV readers
      readr::write_csv(dict, file, append = TRUE, col_names = TRUE)
    })

  # versioned column-level codebook shipped beside the bundle (the keep-vector
  # codebook); served as-is so the in-app download matches the committed file.
  output$dl_codebook <- downloadHandler(
    filename = function() "NEON-SWC-codebook.csv",
    content = function(file) {
      src <- "data/codebook.csv"
      if (file.exists(src)) file.copy(src, file, overwrite = TRUE)
      else writeLines("# codebook.csv not bundled in this build", file)
    })

  ## ---- One-click PDF site report (self-contained, base pdf() + ggplot) ----
  # Shared by the Data-tab "PDF report" button AND the context-band "Report" link
  # (output$dl_report + output$report_band both call write_site_report).
  write_site_report <- function(file) {
      d <- dates_d(); A <- main_a(); B <- sec_a(); st <- input$site
      sm <- D$sites_meta[D$sites_meta$site == st, ]
      uA <- D$analyte_meta$units[D$analyte_meta$analyte == A][1]
      uB <- D$analyte_meta$units[D$analyte_meta$analyte == B][1]
      wide <- D$swc_wide |> filter(site == st, collectDate >= d[1], collectDate <= d[2])
      # the below-detection twin, matched by date: a pair is hollow when either member is below DL
      bdlw <- D$bdl_wide |> filter(site == st, collectDate >= d[1], collectDate <= d[2])
      bi <- match(wide$collectDate, bdlw$collectDate)
      bdl_of <- function(a) if (a %in% names(bdlw)) (suppressWarnings(as.numeric(bdlw[[a]]))[bi] %in% 1) else rep(FALSE, nrow(wide))
      pair <- tibble(collectDate = wide$collectDate,
                     x = suppressWarnings(as.numeric(wide[[A]])),
                     y = suppressWarnings(as.numeric(wide[[B]])),
                     bdl = bdl_of(A) | bdl_of(B)) |> filter(is.finite(x), is.finite(y))
      f <- if (nrow(pair) >= 3) fit_lm(pair) else NULL
      rho <- if (nrow(pair) >= 8) suppressWarnings(stats::cor(pair$x, pair$y, method = "spearman")) else NA
      # same interval rule as the summary strip and the correlation screen
      po <- pair[order(pair$collectDate), , drop = FALSE]
      rho_ci <- spearman_ci(rho, nrow(pair), effective_n(nrow(pair), lag1_acf(po$x), lag1_acf(po$y)), min_n = 8)
      # the same caveats the app puts on these numbers: the censored share of the
      # pair, and any method, detection-limit or site change its samples straddle
      sl_pair <- D$swc_long |> filter(site == st, analyte %in% c(A, B), collectDate >= d[1],
                                      collectDate <= d[2], !implausible)
      censor_txt <- pair_censor_note(pair_censor_share(sl_pair, A, B), A, B)
      eras <- era_breaks_crossed(st, c(A, B), pair$collectDate)
      notes <- sampling_notes_for(st, c(A, B), from = d[1], to = d[2])

      grDevices::pdf(file, width = 8.5, height = 11); on.exit(grDevices::dev.off())
      # PDF-safe theme (base pdf() device can't use the web "Inter" font)
      th <- ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(plot.title = element_text(face = "bold", size = 15),
                       plot.subtitle = element_text(color = "grey40"),
                       plot.caption = element_text(color = "grey35", hjust = 0, size = 9),
                       plot.caption.position = "plot",
                       plot.title.position = "plot",
                       panel.grid.minor = element_blank(), legend.position = "bottom")
      wrap <- function(x, w) paste(strwrap(x, w), collapse = "\n")
      caveats <- c(if (length(eras)) paste0("This pair ", era_span_text(eras), ", so rho and the fit mix samples from both sides of it."),
                   if (!is.null(censor_txt)) paste0(toupper(substr(censor_txt, 1, 1)), substring(censor_txt, 2), "."))

      # Page 1: cover + headline stats, with the caveats on the numbers
      lines <- c(
        sprintf("Site: %s (%s · %s)", sm$siteName %||% st, st, sm$domain %||% ""),
        sprintf("Window: %s to %s", d[1], d[2]),
        sprintf("Analytes: %s  vs  %s", analyte_display(A), analyte_display(B)),
        sprintf("Paired samples: %d", nrow(pair)),
        if (!is.na(rho)) paste0(sprintf("Spearman rho: %.2f", rho),
                                if (is.finite(rho_ci$lo)) sprintf("   (95%% CI %.2f to %.2f)", rho_ci$lo, rho_ci$hi) else "")
        else "Spearman rho: insufficient data (n < 8)",
        if (!is.null(f)) sprintf("OLS R-squared: %.3f   ·   p %s", f$r2, ifelse(f$p < .001, "< 0.001", paste0("= ", signif(f$p, 2)))) else "OLS: insufficient data",
        unlist(lapply(caveats, function(x) strwrap(x, 78))),
        sprintf("Source: NEON Surface Water Chemistry %s · data through %s", D$built$product, D$built$data_through))
      cover <- ggplot() + xlim(0, 1) + ylim(0, 1) + theme_void() +
        annotate("text", x = 0.04, y = 0.92, hjust = 0, fontface = "bold", size = 8, color = PG$main,
                 label = "NEON Water Chemistry") +
        annotate("text", x = 0.04, y = 0.85, hjust = 0, size = 6, label = "Site report") +
        annotate("text", x = 0.04, y = seq(0.74, by = -0.045, length.out = length(lines)),
                 hjust = 0, size = 3.9, label = lines) +
        # how to cite, and the exclusion rule, wrapped to the page
        annotate("text", x = 0.04, y = 0.25, hjust = 0, vjust = 1, size = 2.9, color = "grey30",
                 lineheight = 1.05,
                 label = paste(c(strwrap(paste("Cite:", paste(neon_citation_lines(D$built), collapse = " ")), 105),
                                 "",
                                 strwrap(paste0("Excluded values: ", plausibility_rule_text(), "."), 105)),
                               collapse = "\n")) +
        annotate("text", x = 0.04, y = 0.04, hjust = 0, size = 3, color = "grey50",
                 label = paste0("Generated ", substr(D$built$when, 1, 10), " from a precomputed read-only dataset (no live API)."))
      print(cover)

      # Page 2: how this site was sampled (SITE_EFFORT) and the dated notes for
      # these two analytes in this window (SAMPLING_NOTES), each with its source
      eff <- SITE_EFFORT[SITE_EFFORT$site == st & SITE_EFFORT$year >= as.integer(format(d[1], "%Y")) &
                           SITE_EFFORT$year <= as.integer(format(d[2], "%Y")), , drop = FALSE]
      txt <- list(); y <- 0.95
      put <- function(label, size = 3.2, face = "plain", x = 0.04, step = 0.022, color = "grey15") {
        txt[[length(txt) + 1]] <<- annotate("text", x = x, y = y, hjust = 0, vjust = 1, size = size,
                                            fontface = face, color = color, label = label)
      }
      put("How this site was sampled", size = 6, face = "bold"); y <- y - 0.05
      for (l in strwrap("NEON collects grab samples 15 to 26 times a year in streams and rivers, 12 on a regular schedule and the rest timed to catch high flows, and about 12 times a year in lakes (NEON DP1.20093.001 design).", 100)) {
        put(l); y <- y - 0.022 }
      y <- y - 0.015
      if (nrow(eff)) {
        cols <- c(0.04, 0.16, 0.36, 0.56)
        hdr <- c("Year", "Lab sample dates", "Months sampled", "Most in one month")
        for (k in 1:4) { x0 <- cols[k]; txt[[length(txt) + 1]] <- annotate("text", x = x0, y = y, hjust = 0, vjust = 1, size = 3.2, fontface = "bold", label = hdr[k]) }
        y <- y - 0.024
        for (i in seq_len(nrow(eff))) {
          vals <- c(eff$year[i], eff$dates[i], eff$months[i], eff$busiest[i])
          for (k in 1:4) { x0 <- cols[k]; txt[[length(txt) + 1]] <- annotate("text", x = x0, y = y, hjust = 0, vjust = 1, size = 3.2, label = as.character(vals[k])) }
          y <- y - 0.02
        }
        put(sprintf("Counted from this bundle: dates with an external-lab sample. The last year runs to %s.", D$built$data_through), size = 2.8, color = "grey35")
        y <- y - 0.035
      }
      if (nrow(notes)) {
        put(sprintf("Dated notes for %s and %s in this window", analyte_display(A), analyte_display(B)), size = 4, face = "bold")
        y <- y - 0.03
        for (i in seq_len(nrow(notes))) {
          when <- if (!is.na(notes$end[i]) && notes$end[i] != notes$start[i])
            paste(format(notes$start[i], "%b %Y"), "to", format(notes$end[i], "%b %Y")) else format(notes$start[i], "%b %Y")
          ls <- strwrap(paste0(when, " · ", notes$text[i], " (", notes$source_label[i], ")"), 105)
          if (y - 0.02 * length(ls) < 0.03) { put("More notes: How this site was sampled, in the app.", size = 2.8); break }
          for (l in ls) { put(l, size = 3); y <- y - 0.02 }
          y <- y - 0.008
        }
      }
      print(Reduce(`+`, txt, ggplot() + xlim(0, 1) + ylim(0, 1) + theme_void()))

      # Page 3: time series (both analytes, faceted, real units); implausible
      # extremes dropped; open markers = below the detection limit; dashed lines
      # and light bands = the SAMPLING_NOTES marks for each analyte; no line
      # crosses a sampling gap
      labs_ <- c(axis_title(A, uA), axis_title(B, uB))
      sl <- D$swc_long |> filter(site == st, analyte %in% c(A, B), collectDate >= d[1], collectDate <= d[2], !implausible,
                                 is.finite(value)) |>
        mutate(lab = factor(ifelse(analyte == A, labs_[1], labs_[2]), levels = labs_),
               bdl = belowDetection %in% 1)
      k_nd <- sum(sl_pair$belowDetection %in% 1 & !is.finite(sl_pair$value))
      if (nrow(sl)) {
        sl <- dplyr::bind_rows(lapply(split(sl, sl$analyte), function(x) break_at_gaps(x, st, x$analyte[1])))
        rng <- range(sl$collectDate)
        mk <- dplyr::bind_rows(lapply(intersect(c(A, B), unique(sl$analyte)), function(a) {
          m <- time_marks(st, a, rng[1], rng[2])
          if (nrow(m)) m$lab <- factor(if (a == A) labs_[1] else labs_[2], levels = labs_)
          m
        }))
        g <- ggplot(sl, aes(collectDate, value))
        if (nrow(mk) && any(mk$type == "band"))
          g <- g + geom_rect(data = mk[mk$type == "band", ], inherit.aes = FALSE,
                             aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf), fill = "grey55", alpha = .14) +
            geom_text(data = mk[mk$type == "band", ], inherit.aes = FALSE,
                      aes(x = x0, y = -Inf, label = label), hjust = -0.03, vjust = -0.5, size = 2.6, color = "grey30")
        if (nrow(mk) && any(mk$type == "line"))
          g <- g + geom_vline(data = mk[mk$type == "line", ], aes(xintercept = x0),
                              linetype = "dashed", color = "grey40", linewidth = .4) +
            geom_text(data = mk[mk$type == "line", ], inherit.aes = FALSE,
                      aes(x = x0, y = Inf, label = label), angle = 90, hjust = 1.05, vjust = -0.45,
                      size = 2.6, color = "grey30")
        print(g +
          geom_line(aes(color = lab), linewidth = .6, na.rm = TRUE) +
          geom_point(aes(color = lab, shape = bdl), size = 1.5, na.rm = TRUE) +
          scale_color_manual(values = setNames(c(PG$main, PG$secondary), labs_), guide = "none") +
          scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                             labels = c(`FALSE` = "measured", `TRUE` = "below detection (reported value)"), name = NULL) +
          facet_wrap(~lab, ncol = 1, scales = "free_y", strip.position = "left") +
          labs(x = NULL, y = NULL, title = paste0(sm$siteName %||% st, " · analytes through time"),
               subtitle = if (k_nd > 0) sprintf("%d below-detection samples have no reported value and are not drawn.", k_nd) else NULL,
               caption = if (nrow(mk)) wrap("Dashed lines: method, detection-limit or site changes. Bands: sampling gaps and NEON's flagged windows. Notes on page 2.", 110) else NULL) +
          th + theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90)))
      }

      # Page 4: regression; open markers = either member below the detection limit
      if (!is.null(f)) {
        sub <- sprintf("OLS · R² = %.3f · p %s · n = %d", f$r2,
                       ifelse(f$p < .001, "< 0.001", paste0("= ", signif(f$p, 2))), nrow(pair))
        print(ggplot(pair, aes(x, y)) +
          geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = PG$main, fill = PG$main, alpha = .15) +
          geom_point(aes(shape = bdl), color = PG$secondary, alpha = .8, size = 2) +
          scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                             labels = c(`FALSE` = "both measured", `TRUE` = "either below detection"), name = NULL) +
          labs(x = axis_title(A, uA), y = axis_title(B, uB),
               title = paste0(analyte_display(B), " vs ", analyte_display(A)), subtitle = sub,
               caption = if (length(caveats)) wrap(paste(caveats, collapse = " "), 110) else NULL) + th)
      }

      # Page 5: seasonal climatology of the main analyte; implausible extremes
      # dropped; open markers = below the detection limit
      cl <- D$swc_long |> filter(site == st, analyte == A, collectDate >= d[1], collectDate <= d[2], !implausible,
                                 is.finite(value)) |>
        mutate(month = lubridate::month(collectDate, label = TRUE), bdl = belowDetection %in% 1)
      if (nrow(cl) >= 6) print(
        ggplot(cl, aes(month, value)) +
          geom_boxplot(outlier.shape = NA, fill = PG$main, alpha = .18, color = PG$main) +
          geom_jitter(aes(shape = bdl), width = .15, height = 0, color = PG$main, alpha = .6, size = 1.5) +
          scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                             labels = c(`FALSE` = "measured", `TRUE` = "below detection (reported value)"), name = NULL) +
          labs(x = NULL, y = axis_title(A, uA), title = paste0("Monthly climatology · ", analyte_display(A))) + th)
  }
  output$dl_report <- downloadHandler(
    filename = function() paste0(fn_base(), "-report.pdf"),
    content  = write_site_report)
  # context-band "Report" link — same PDF, reachable from every tab
  output$report_band <- downloadHandler(
    filename = function() paste0(fn_base(), "-report.pdf"),
    content  = write_site_report)

  ## ---- Two sites: same analyte at site A vs site B ----
  output$two_sites_note <- renderUI({
    s2name <- D$sites_meta$siteName[match(input$site_b, D$sites_meta$site)]
    div(class = "scope-note", style = "margin:.1rem 0 .4rem",
        sprintf("Comparing %s at %s vs %s.", analyte_display(main_a()),
                D$sites_meta$siteName[match(input$site, D$sites_meta$site)] %||% input$site,
                s2name %||% input$site_b))
  })
  output$two_sites <- renderPlotly({ safe_plotly({
    d <- dates_d(); A <- main_a(); s1 <- input$site; s2 <- input$site_b %||% DEF_SITE_B
    dall <- D$swc_long |> filter(analyte == A, site %in% c(s1, s2),
                                 collectDate >= d[1], collectDate <= d[2], !implausible) |>
      arrange(collectDate)
    # blank-value non-detects are never a value: counted, and drawn as the rug
    df <- dall |> filter(is.finite(value))
    nd <- dall |> filter(!is.finite(value), belowDetection %in% 1)
    if (!nrow(df)) return(plotly_message("No data for this analyte at these sites in this window.", mode()))
    unit <- df$units[1]
    lab <- function(s) paste0(s, " · ", D$sites_meta$siteName[match(s, D$sites_meta$site)])
    n_lab <- function(s) { x <- dall[dall$site == s, ]
      paste0(s, " n = ", nrow(x), bdl_note(sum(x$belowDetection %in% 1))) }
    df <- df |> mutate(siteLab = ifelse(site == s1, lab(s1), lab(s2)),
                       bdl = belowDetection %in% 1)
    df$card <- NA_character_
    for (s in unique(df$site)) {
      ix <- which(df$site == s)
      df$card[ix] <- pin_cards_by_date(s, dall[dall$site == s, ], df$collectDate[ix])
    }
    # each site's line stops at its own sampling gaps (SAMPLING_NOTES)
    df <- dplyr::bind_rows(lapply(split(df, df$site), function(x) break_at_gaps(x, x$site[1], A)))
    pal <- setNames(c(COL$main, COL$secondary), c(lab(s1), lab(s2)))
    p2 <- plot_ly(df, x = ~collectDate, y = ~value, color = ~siteLab, colors = pal,
            type = "scatter", mode = "markers+lines", line = list(width = 2),
            # hollow markers = reported below the detection limit
            marker = list(size = 6, symbol = ~ifelse(bdl, "circle-open", "circle")),
            customdata = ~card,
            hovertemplate = ~paste0("<b>", siteLab, "</b><br>%{x|%b %d, %Y}<br>%{y:.4g} ", pretty_unit(unit, A),
                                    ifelse(bdl, " (below DL)", ""), "<extra></extra>"))
    p2 <- nd_rug(p2, nd, rug_y(df$value[is.finite(df$value)]), who = nd$site)
    # plotly drops the top-anchor shift from a multi-line title, so y = 0.98 put
    # its first line above the figure: pin it to the top with padding instead.
    # On a phone the modebar is always shown and the two counts do not fit on
    # one line: start below the modebar and give each count a line.
    nw <- isTRUE(narrow())
    grey <- function(s) paste0("<span style='font-size:11.5px;color:#9aa4ad'>", htmltools::htmlEscape(s), "</span>")
    ttl <- list(text = paste0(analyte_display(A), " · two sites<br>",
                              if (nw) paste0(grey(n_lab(s1)), "<br>", grey(n_lab(s2)))
                              else grey(paste0(n_lab(s1), " · ", n_lab(s2)))),
                font = list(size = 14), xref = "container", yref = "container",
                x = 0, xanchor = "left", y = 1, yanchor = "top", pad = list(l = 10, t = if (nw) 44 else 20))
    # the rotated y title ran taller than a phone's plot area, into the title
    ytl <- if (nw) list(text = wrap_plotly_label(axis_title(A, unit), 30)$text, font = list(size = 13))
           else axis_title(A, unit)
    p2 <- p2 |>
      layout(hovermode = "x unified",
             yaxis = list(title = ytl, automargin = nw),
             xaxis = list(title = "", type = "date", showspikes = TRUE, spikemode = "across",
                          spikethickness = 1, spikecolor = "#9aa7b0", spikedash = "dot"),
             legend = list(orientation = "h", y = -0.22, x = 0),
             margin = list(t = if (nw) 44 + 3 * 18 + 8 else 64, b = 74),
             title = ttl)
    p2 <- add_time_context(p2, A, min(dall$collectDate), max(dall$collectDate), D$built,
                           site = c(s1, s2), prefix_site = TRUE, narrow = narrow())
    p2 |> plotly_theme(mode(), narrow()) |> plotly_clean(paste0(s1, "_vs_", s2, "_", A))
  }, mode()) })

  ## ---- Explore map: leaflet picker; markers coloured by the main analyte -----
  # Suite standard (matches Small Mammal / My Little Inverts): a STATIC
  # leafletOutput in the UI (its JS deps land in <head> so it binds reliably on
  # Connect Cloud), a keyed CARTO Positron tile basemap via add_suite_basemap(),
  # each site's analyte mean, and the site-choice buttons bound DIRECTLY into each
  # marker popup (NOT a marker_click -> leafletProxy round-trip, which silently
  # fails once the tab has been hidden and re-shown). The base map is drawn once;
  # re-colouring on analyte / window / selected-site change is a leafletProxy swap
  # so the user's pan & zoom are preserved.

  # one row per site with its MEDIAN for the active analyte/window (a median, so
  # one storm sample cannot set a site's colour). Implausible singletons (ANC
  # 927, Fe 931) are excluded so one artifact can't blow out the continent-wide
  # YlGnBu scale and floor every other site.
  #   med         the colour: the median of the 12 monthly medians, each calendar
  #               month weighted equally (NEON times about half of stream samples
  #               to flow events); effort audit 2026-12, D4
  #   med_samples the plain sample median (popup and hover)
  #   from        for an analyte whose medians start at an era (the July 2019
  #               nutrient method change), the window's start moves to that date
  #               when the window straddles it (D1, SAMPLING_NOTES median_after)
  #   nobs        every sample (incl. blank-value non-detects)
  #   n_below     below-detection count; share_below = n_below / nobs
  #   mostly_bdl  more than half below detection: drawn grey, no number shown
  map_site_avg <- function(ana, d) {
    dw <- median_window(ana, d)
    D$swc_long |>
      filter(analyte == ana, collectDate >= dw[1], collectDate <= dw[2], !implausible) |>
      group_by(site) |>
      summarise(med = mb_median(value, belowDetection, collectDate),
                med_samples = nd_median(value, belowDetection),
                nobs = dplyr::n(), n_below = sum(belowDetection == 1, na.rm = TRUE),
                .groups = "drop") |>
      mutate(share_below = ifelse(nobs > 0, n_below / nobs, NA_real_),
             mostly_bdl = is.finite(share_below) & share_below > 0.5,
             from = if (dw[1] > as.Date(d[1])) dw[1] else as.Date(NA))
  }
  # the line under the splash map: how the colour's median is taken
  output$map_hint <- renderText({
    ana <- main_a(); d <- dates_d(); req(ana, length(d) == 2)
    dw <- median_window(ana, d)
    paste0("Darker = higher site median, each calendar month weighted equally (NEON times about half of ",
           "stream samples to flow events) · grey = not measured here, or below the detection limit.",
           if (dw[1] > as.Date(d[1])) paste0(" ", MEDIAN_ERA_NOTE) else "")
  })

  # the choice card bound to each marker: site facts + the two buttons. They fire
  # the SAME inputs the server already handles (mapExplore loads the site and
  # opens Overview; mapInfo opens the About modal), so no new server wiring is needed.
  # The Explore button closes its own popup first: the splash hides right after,
  # and an open popup's autoPan on a hidden map can loop.
  map_popup_html <- function(code, ana, med, nobs, unit, n_below = 0L, mostly_bdl = FALSE,
                             med_samples = NA_real_, from = as.Date(NA)) {
    sm <- D$sites_meta[D$sites_meta$site == code, ]
    where <- paste(stats::na.omit(c(as.character(sm$state[1]),
      if (!is.na(sm$domain[1])) paste("NEON", sm$domain[1]) else NA)), collapse = " &middot; ")
    nb <- as.integer(n_below %||% 0L); nb[is.na(nb)] <- 0L
    val <- if (isTRUE(mostly_bdl))
      sprintf("<div class='wc-pop-v wc-pop-na'><b>%s</b>: most samples below the detection limit (%s of %s)</div>",
              analyte_display(ana), format(nb, big.mark = ","), format(nobs, big.mark = ",")) else
      if (is.finite(med))
      sprintf("<div class='wc-pop-v'><b>%s</b>: %s %s <span class='wc-pop-sub'>(median, each calendar month weighted equally; n=%s%s%s)</span><br><span class='wc-pop-sub'>Sample median %s</span></div>",
              analyte_display(ana), signif(med, 3), unit, format(nobs, big.mark = ","),
              if (nb > 0) sprintf(", %s below DL", format(nb, big.mark = ",")) else "",
              if (!is.na(from)) paste0(", samples from ", format(from, "%b %Y")) else "",
              if (is.finite(med_samples)) paste(signif(med_samples, 3), unit) else "below the detection limit") else
      if (isTRUE(nobs > 0))
      # the month-balanced median fell among blank non-detects (TSS at WLOU)
      sprintf("<div class='wc-pop-v wc-pop-na'><b>%s</b>: median below the detection limit, each calendar month weighted equally (%s of %s below DL)</div>",
              analyte_display(ana), format(nb, big.mark = ","), format(nobs, big.mark = ",")) else
      sprintf("<div class='wc-pop-v wc-pop-na'>no %s in this window</div>", analyte_display(ana))
    cov <- sprintf("<div class='wc-pop-n'><b>%s</b> obs &middot; <b>%s</b> analytes</div>",
                   format(ifelse(is.na(sm$n_obs[1]), 0L, sm$n_obs[1]), big.mark = ","),
                   ifelse(is.na(sm$n_analytes[1]), 0L, sm$n_analytes[1]))
    htmltools::HTML(sprintf(
      "<div class='wc-pop'>
         <div class='wc-pop-t'>%s <span class='wc-pop-code'>(%s)</span></div>
         <div class='wc-pop-s'>%s</div>
         %s%s
         <div class='wc-pop-actions'>
           <button type='button' class='wc-pop-btn wc-pop-go' onclick=\"try{var w=HTMLWidgets.find('#map');if(w&&w.getMap)w.getMap().closePopup();}catch(e){};if(window.wcVeilOn)wcVeilOn();Shiny.setInputValue('mapExplore','%s',{priority:'event'});\">Explore this site &rarr;</button>
           <button type='button' class='wc-pop-btn wc-pop-info' onclick=\"Shiny.setInputValue('mapInfo','%s',{priority:'event'});\">About this site</button>
         </div>
       </div>",
      htmltools::htmlEscape(sm$siteName[1] %||% code), code, where, val, cov, code, code))
  }

  # draw (or re-draw) every site marker + the colour legend onto a leaflet map OR
  # a leafletProxy. The selected site gets a larger, secondary-ringed marker.
  draw_site_markers <- function(map, ana, d, sel) {
    m <- D$sites_meta |> filter(is.finite(lat), is.finite(long)) |>
      left_join(map_site_avg(ana, d), by = "site") |> mutate(is_sel = site == sel)
    unit <- pretty_unit(D$analyte_meta$units[D$analyte_meta$analyte == ana][1], ana)
    map <- map |> leaflet::clearGroup("sites") |> leaflet::clearControls()
    if (!nrow(m)) return(map)
    # a site whose samples are mostly below detection is drawn grey like "not
    # measured": its median would be a detection-limit artifact, not chemistry
    m <- m |> mutate(mostly_bdl = dplyr::coalesce(mostly_bdl, FALSE),
                     colour_ok = is.finite(med) & !mostly_bdl)
    has_v <- m |> filter(colour_ok); no_v <- m |> filter(!colour_ok)
    # heavy-tail-safe colour channel: log10(site median) for skewed analytes, clamped
    # to p5/p95, legend ticking in TRUE units (so PRPO can't wash the rest out)
    csc <- if (nrow(has_v)) map_colour_scale(has_v$med, ana) else NULL
    pal <- NULL
    if (!is.null(csc)) {
      dom <- c(csc$cmin, csc$cmax); if (dom[1] == dom[2]) dom[2] <- dom[1] + 1e-9
      pal <- leaflet::colorNumeric("YlGnBu", domain = dom)   # darker = higher
    }
    # phone (<700px): bigger tap targets and the legend moved off the popup's footprint
    is_narrow <- isTRUE(isolate(narrow()))
    pop_opts <- leaflet::popupOptions(maxWidth = 260, minWidth = 200, autoPan = TRUE,
      autoPanPadding = c(12, 40), keepInView = FALSE, closeButton = TRUE,
      closeOnClick = FALSE, className = "wc-pop-card")
    pops <- function(df) vapply(seq_len(nrow(df)),
      function(i) as.character(map_popup_html(df$site[i], ana, df$med[i], df$nobs[i], unit,
                                              df$n_below[i] %||% 0L, df$mostly_bdl[i],
                                              df$med_samples[i], df$from[i])), character(1))

    if (nrow(no_v))
      map <- leaflet::addCircleMarkers(map, data = no_v, lng = ~long, lat = ~lat, group = "sites",
        radius = if (is_narrow) ifelse(no_v$is_sel, 11, 8) else ifelse(no_v$is_sel, 9, 5.5), stroke = TRUE, weight = ifelse(no_v$is_sel, 2.4, .8),
        color = ifelse(no_v$is_sel, COL$secondary, "#ffffff"), fillColor = "#cdd5da", fillOpacity = .85,
        label = lapply(no_v$site, function(s) htmltools::HTML(sprintf("<b>%s</b> &middot; tap for options", s))),
        popup = pops(no_v), popupOptions = pop_opts,
        options = leaflet::markerOptions(riseOnHover = TRUE))
    if (nrow(has_v))
      map <- leaflet::addCircleMarkers(map, data = has_v, lng = ~long, lat = ~lat, group = "sites",
        radius = if (is_narrow) ifelse(has_v$is_sel, 14, 11) else ifelse(has_v$is_sel, 12, 8), stroke = TRUE, weight = ifelse(has_v$is_sel, 2.6, 1),
        color = ifelse(has_v$is_sel, COL$secondary, "#ffffff"), fillColor = pal(csc$z), fillOpacity = .9,
        label = lapply(seq_len(nrow(has_v)), function(i) htmltools::HTML(sprintf(
          "<b>%s</b> &middot; median %s %s<br><span style='font-size:11px'>each calendar month weighted equally &middot; sample median %s</span>",
          has_v$site[i], signif(has_v$med[i], 3), unit,
          if (is.finite(has_v$med_samples[i])) signif(has_v$med_samples[i], 3) else "below DL"))),
        popup = pops(has_v), popupOptions = pop_opts,
        options = leaflet::markerOptions(riseOnHover = TRUE))
    if (!is.null(csc)) {
      ttl <- HTML(sprintf("%s<br><span style='font-weight:400'>%s%s</span>", analyte_display(ana),
                          unit, if (isTRUE(csc$log)) " (log)" else ""))
      map <- leaflet::addLegend(map, position = if (is_narrow) "topright" else "bottomright", colors = pal(csc$tickvals),
                                labels = csc$ticktext, title = ttl, opacity = .9, className = "info legend")
    }
    map
  }

  # base map drawn ONCE (tiles + view + initial markers, isolated so changes go
  # through the proxy below instead of a full re-render)
  output$map <- leaflet::renderLeaflet({
    validate(need(any(is.finite(D$sites_meta$lat) & is.finite(D$sites_meta$long)),
                  "No site coordinates are available in this bundle."))
    leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 2, worldCopyJump = TRUE)) |>
      add_suite_basemap("CartoDB.Positron", noWrap = TRUE) |>
      leaflet::setView(lng = -96, lat = 44, zoom = 3) |>
      draw_site_markers(isolate(main_a()), isolate(dates_d()), isolate(input$site))
  })
  # keep the map alive while the Explore tab is hidden so leafletProxy stays valid
  outputOptions(output, "map", suspendWhenHidden = FALSE)

  # re-colour markers + legend when the analyte, window, or selected site changes.
  # narrow() is a trigger too: the base map is drawn with isolate() and may paint
  # before client_w arrives, so a phone's first frame would otherwise keep desktop
  # marker radii and the bottom-right legend until the next analyte change.
  observeEvent(list(main_a(), dates_d(), input$site, narrow()), {
    draw_site_markers(leaflet::leafletProxy("map"), main_a(), dates_d(), input$site)
  }, ignoreInit = TRUE)

  # ---- Map site-picker: tap a marker -> its choice popup (Explore | About) ----
  # The choice card is bound DIRECTLY into each leaflet marker popup (see
  # map_popup_html / draw_site_markers above), so a tap opens it client-side — no
  # marker_click -> leafletProxy round-trip (which silently fails once the tab has
  # been hidden and re-shown). The popup's "Explore" button sets input$mapExplore
  # (load + jump to Compare); "About" sets input$mapInfo (the info modal below).
  # This app has a SINGLE site selectize (no state cascade), so selecting the site
  # already syncs the one selector. rv$pendingSite is kept for parity with the
  # cascade siblings and to document the shared-load pattern.
  rv <- reactiveValues(pendingSite = NULL)

  # ---- enter_site: the single visual-gate path -----------------------------
  # Select the site (input$site is ALWAYS a valid site — never empty — so every
  # downstream reactive keeps working; the flow is gated VISUALLY, not by a null
  # input), then hide the splash and reveal the main tabs, and dismiss the corner
  # nudge. `tab` is the nav_panel to land on (default Overview).
  # `push`: add ONE browser-history entry for this site entry (the persist
  # observer below then keeps that entry current with mode = "replace"). FALSE
  # when the URL already says this site (a deep link, or browser Back/Forward).
  # The open marker popup is closed client-side (the popup's Explore onclick and
  # kickMaps): leaflet's clearPopups() only clears addPopups() popups.
  enter_site <- function(site, tab = "Overview", push = TRUE) {
    if (is.null(site) || length(site) != 1 || !(site %in% D$sites_meta$site)) return(invisible())
    same_view <- isTRUE(isolate(loaded())) && identical(isolate(input$site), site)
    # The working veil says when a site is ready: shiny:inputchanged on the site
    # input raises it and the next shiny:idle clears it. With the tabs hidden and
    # this site already selected (a deep link to the default site, or a return to
    # the site just left), the value does not change, and the event fires only
    # because the select binding reports every update. The reveal below raises
    # the veil itself, so this path does not depend on that.
    veil_on_reveal <- !isTRUE(isolate(loaded())) && identical(isolate(input$site), site)
    phone <- isTRUE(isolate(narrow()))
    # Hold the veil for this load (wcVeilHold in the veil script). Sent now, it
    # reaches the browser before the idle Shiny sends ahead of this flush, which
    # cleared a veil raised by a Search "Go to site" click before the switch.
    shinyjs::runjs(sprintf("if (window.wcVeilHold) wcVeilHold('%s');", site))
    updateSelectizeInput(session, "site", selected = site)
    if (isTRUE(push) && !same_view)
      updateQueryString(paste0("?site=", utils::URLencode(site, reserved = TRUE)), mode = "push")
    nav_select("main_tabs", tab)
    loaded(TRUE)   # arm the state-persist + deep-link observer (delighters 1 & 2)
    # nav_select() and updateSelectizeInput() reach the browser with the end of
    # this flush, but shinyjs messages go out at once, and Shiny reports idle
    # just before the flush. Shown at once, the tabs were on screen with no veil
    # up before the switch to `tab` landed, and a tab chosen then was switched
    # back. So the reveal waits for the flush.
    session$onFlushed(function() {
      shinyjs::hide("splash"); shinyjs::show("mainTabsWrap")
      shinyjs::hide("splashGuide")
      if (veil_on_reveal) {
        shinyjs::runjs("if (window.wcVeilOn) wcVeilOn();")
        # cleared at the next shiny:idle; if no work follows, at the next flush;
        # while this load's hold lasts, the hold clears it instead
        session$onFlushed(function() shinyjs::runjs("if (window.wcVeilOff && !window.wcHold) wcVeilOff();"), once = TRUE)
      }
      # the switch to `tab` has landed: the hold now waits for the band
      shinyjs::runjs(sprintf("if (window.wcVeilFlushed) wcVeilFlushed('%s');", site))
      # phone: the summary strip + band push the tabs below the fold; land on them
      if (phone)
        shinyjs::runjs("setTimeout(function(){var e=document.getElementById('main_tabs');if(e)e.closest('.card').scrollIntoView({behavior:'auto',block:'start'});},150)")
    }, once = TRUE)
    invisible(TRUE)
  }

  # ---- browser Back / Forward ------------------------------------------------
  # Shiny only refreshes clientData$url_search on popstate when the value
  # differs from the last one it sent, and our pushState/replaceState writes
  # never update it, so it goes stale (Back to "?" after a push from "?" is
  # never reported). APP_LISTENERS_JS sends location.search on every popstate as
  # input$wc_nav (priority event) instead. No site in the URL -> the splash; a
  # site that is not the one on screen -> enter it without pushing again (the
  # loaded() flag + push = FALSE keep this from looping).
  observeEvent(input$wc_nav, {
    q <- tryCatch(parseQueryString(input$wc_nav %||% ""), error = function(e) list())
    if (is.null(q$site) || !(q$site %in% D$sites_meta$site)) {
      if (!isTRUE(loaded())) return(invisible())
      loaded(FALSE)
      shinyjs::show("splash"); shinyjs::hide("mainTabsWrap")
      session$sendCustomMessage("kickMaps", list())
      return(invisible())
    }
    if (isTRUE(loaded()) && identical(q$site, input$site)) return(invisible())
    pres <- site_present(q$site)
    if (length(q$main) == 1 && q$main %in% pres)
      updateSelectizeInput(session, "analyte_main", selected = q$main)
    if (length(q$sec) == 1 && q$sec %in% pres)
      updateSelectizeInput(session, "analyte_secondary", selected = q$sec)
    enter_site(q$site, push = FALSE)
  })

  # The last step of a site load's veil hold: the browser pings once the switch
  # has landed and the context band names the site, and the answer goes out after
  # the flush that carries the work of everything sent before the ping.
  observeEvent(input$wc_ready_ping, {
    n <- suppressWarnings(as.integer(input$wc_ready_ping))
    if (length(n) != 1L || is.na(n)) return(invisible())
    session$onFlushed(function() shinyjs::runjs(sprintf("if (window.wcVeilPong) wcVeilPong(%d);", n)), once = TRUE)
  })

  # the shared load path used by the map popup, the About modal footer, and the
  # browse list: enter the loaded view (lands on Overview).
  load_site <- function(site, tab = "Overview") enter_site(site, tab)

  # ---- delighters 1 & 2: persist the view + keep a deep-linkable URL ---------
  # While a site is loaded, mirror the live state to localStorage (so a returning
  # visitor can be auto-restored) AND to the address bar (so the current view is
  # a shareable link). Both are gated on `loaded` so nothing is written on the
  # splash. The save fires on every site / analyte / date change.
  observe({
    if (!isTRUE(loaded())) return()
    site <- input$site; m <- main_a(); s <- sec_a()
    req(site %in% D$sites_meta$site)
    # Persist site + analyte pair only; the date window is intentionally NOT saved.
    # A resumed or shared view lands on the site's full span (the common case Aaron
    # wants), and it sidesteps a cross-site observer race where the site-change
    # span-reset would clobber a restored sub-window anyway.
    session$sendCustomMessage("wc_save_state",
      list(site = site, main = m %||% "", sec = s %||% ""))
    updateQueryString(sprintf("?site=%s&main=%s&sec=%s",
      utils::URLencode(site, reserved = TRUE),
      utils::URLencode(m %||% "", reserved = TRUE),
      utils::URLencode(s %||% "", reserved = TRUE)), mode = "replace")
  })

  # The dates of a note: "Jul 2019", or "Mar 2020 to Dec 2021" for a window.
  note_when <- function(start, end) {
    ifelse(is.na(end) | format(end, "%Y-%m") == format(start, "%Y-%m"),
           format(start, "%b %Y"), paste(format(start, "%b %Y"), "to", format(end, "%b %Y")))
  }
  # One note as a list item: its dates, its sentence, and NEON's source (linked).
  note_li <- function(n, i) tags$li(
    tags$b(note_when(n$start[i], n$end[i])), " · ", n$text[i], " ",
    if (!is.na(n$source_url[i]))
      tags$a(class = "scope-note", href = n$source_url[i], target = "_blank", rel = "noopener",
             paste0("(", n$source_label[i], ")"))
    else tags$span(class = "scope-note", paste0("(", n$source_label[i], ")")))

  # "How this site was sampled": NEON's design in one sentence, the effort spent
  # at this site in each year (SITE_EFFORT), and every SAMPLING_NOTES row that
  # applies to the site, each with its source.
  sampling_modal <- function(code) {
    sm <- D$sites_meta[D$sites_meta$site == code, ]
    nm <- if (nrow(sm) && !is.na(sm$siteName[1])) sm$siteName[1] else code
    eff <- SITE_EFFORT[SITE_EFFORT$site == code, , drop = FALSE]
    notes <- sampling_notes_for(code)
    cell <- function(x, th = FALSE) if (th) tags$th(scope = "col", x) else tags$td(x)
    eff_ui <- if (nrow(eff)) tags$div(class = "table-responsive",
      tags$table(class = "table table-sm mb-1 hs-effort",
        tags$thead(tags$tr(cell("Year", TRUE), cell("Lab sample dates", TRUE),
                           cell("Months sampled", TRUE), cell("Most in one month", TRUE))),
        tags$tbody(lapply(seq_len(nrow(eff)), function(i) tags$tr(
          cell(eff$year[i]), cell(eff$dates[i]), cell(eff$months[i]), cell(eff$busiest[i]))))))
      else tags$p(class = "scope-note", "This bundle holds no lab samples for this site.")
    modalDialog(
      title = tagList(bs_icon("calendar3"), " How this site was sampled",
                      span(class = "scope-note", paste0(" · ", nm, " (", code, ")"))),
      easyClose = TRUE, size = "m", footer = modalButton("Close"),
      tags$p(class = "mb-2", "NEON collects grab samples 15 to 26 times a year in streams and rivers, 12 on a regular schedule and the rest timed to catch high flows, and about 12 times a year in lakes.",
             tags$span(class = "scope-note", " (NEON DP1.20093.001 design)")),
      eff_ui,
      tags$p(class = "scope-note small",
        sprintf("Counted from this bundle: dates with an external-lab sample. The last year runs to %s.",
                D$built$data_through %||% "the latest bundled date")),
      if (nrow(notes)) tagList(
        tags$h6(class = "mt-3 mb-1", bs_icon("journal-text"), " Dated notes for this site"),
        tags$ul(class = "mb-0 small", lapply(seq_len(nrow(notes)), function(i) note_li(notes, i)))))
  }

  site_info_modal <- function(code) {
    sm <- D$sites_meta[D$sites_meta$site == code, ]
    if (!nrow(sm)) return(modalDialog(title = "Site info", easyClose = TRUE,
      footer = modalButton("Close"), p("No details are available for this site.")))
    dash <- function(x) if (length(x) == 0 || is.na(x) || !nzchar(as.character(x))) "not recorded" else as.character(x)
    coords <- if (!is.na(sm$lat[1]) && !is.na(sm$long[1])) sprintf("%.3f, %.3f", sm$lat[1], sm$long[1]) else "not recorded"
    # NEON notes that name this site (the notes for every site live in "How this
    # site was sampled", linked below)
    notes <- sampling_notes_for(code)
    notes <- notes[notes$site != "all", , drop = FALSE]
    notes_ui <- tagList(
      if (nrow(notes)) tagList(
        tags$h6(class = "mt-3 mb-1", bs_icon("journal-text"), " NEON notes for this site"),
        tags$ul(class = "mb-1 small", lapply(seq_len(nrow(notes)), function(i) note_li(notes, i)))),
      tags$p(class = "mt-2 mb-0 small",
        tags$a(href = "#", class = "info-link",
               onclick = sprintf("Shiny.setInputValue('hs_site','%s',{priority:'event'});return false;", code),
               "How this site was sampled")))
    modalDialog(
      title = tagList(bs_icon("geo-alt-fill"), " ", sm$siteName[1] %||% code,
                      span(class = "scope-note", paste0(" (", code, ")"))),
      easyClose = TRUE, size = "m",
      footer = tagList(
        modalButton("Close"),
        actionButton("mapExplore_btn2", tagList("Explore this site ", bs_icon("arrow-right")),
          class = "btn-primary",
          onclick = sprintf("Shiny.setInputValue('mapExplore','%s',{priority:'event'});", code))),
      tags$dl(class = "row mb-0",
        tags$dt(class = "col-5", "Where"),
        tags$dd(class = "col-7", paste0(dash(sm$state[1]), " · NEON ", dash(sm$domain[1]))),
        tags$dt(class = "col-5", "Coordinates"),
        tags$dd(class = "col-7", coords),
        tags$dt(class = "col-5", "Site type"),
        tags$dd(class = "col-7", dash(sm$siteType[1])),
        tags$dt(class = "col-5", "Records"),
        tags$dd(class = "col-7", sprintf("%s observations across %s analytes",
          format(ifelse(is.na(sm$n_obs[1]), 0L, sm$n_obs[1]), big.mark = ","),
          ifelse(is.na(sm$n_analytes[1]), 0L, sm$n_analytes[1]))),
        tags$dt(class = "col-5", "Coverage"),
        tags$dd(class = "col-7", sprintf("%s to %s",
          if (!is.na(sm$first[1])) format(sm$first[1], "%b %Y") else "not recorded",
          if (!is.na(sm$last[1])) format(sm$last[1], "%b %Y") else "not recorded"))),
      notes_ui)
  }

  # "Explore this site" (map-marker popup OR About modal footer) -> load it.
  # The popup button fires mapExplore directly; removeModal() is a harmless no-op
  # when the trigger was the marker popup rather than the About modal.
  observeEvent(input$mapExplore, {
    removeModal()
    load_site(input$mapExplore)
  })
  # "About this site" -> instant info card (no load).
  observeEvent(input$mapInfo, {
    s <- input$mapInfo
    if (!is.null(s) && nzchar(s)) showModal(site_info_modal(s))
  })

  # Browse-all-sites list (under the splash map) -> same shared load path:
  # select the site (syncs the by-name selectize) and enter the loaded view.
  observeEvent(input$pickFromList, {
    site <- input$pickFromList
    if (!is.null(site) && length(site) == 1 && site %in% D$sites_meta$site) {
      rv$pendingSite <- site   # documents the shared-pick pattern; single selector syncs directly
      load_site(site)
    }
  })

  # by-name "Explore this site" button on the splash -> enter the current site.
  # A cleared site box is not a silent no-op: say what is missing.
  observeEvent(input$loadBtn, {
    if (is.null(input$site) || !(input$site %in% D$sites_meta$site)) {
      showNotification("Pick a site first.", type = "warning")   # the veil clears on shiny:idle
      return(invisible())
    }
    load_site(input$site)
  })

  # ---- FLAGSHIP: the best 3 seconds -----------------------------------------
  # Load Sycamore Creek, set the flagship preset pair (specificConductanceField
  # vs ANC), and land straight on the Relationship fit (r ~ 0.86). The preset
  # observer maps PRESETS[[name]] onto both analyte selectors; ordering the
  # updates before enter_site keeps input$site valid the whole time.
  # Factored into go_flagship() so the splash "Try the flagship example" button
  # AND the in-app "Reset to flagship example" link (context band) share one path.
  go_flagship <- function() {
    flag_name <- names(PRESETS)[1]                 # "Ionic strength vs buffering (flagship)"
    updateSelectizeInput(session, "site", selected = DEF_SITE)
    updateSelectInput(session, "preset", selected = flag_name)
    pr <- PRESETS[[flag_name]]
    updateSelectizeInput(session, "analyte_main", selected = pr[1])
    updateSelectizeInput(session, "analyte_secondary", selected = pr[2])
    enter_site(DEF_SITE, tab = "Relationship")
  }
  observeEvent(input$flagship,      go_flagship())
  observeEvent(input$resetFlagship, go_flagship())   # in-app "back to the showcase" link

  # ---- Overview home-nav quick-jump grid ------------------------------------
  observeEvent(input$goRelationship, nav_select("main_tabs", "Relationship"))
  observeEvent(input$goCompare,      nav_select("main_tabs", "Compare"))
  observeEvent(input$goSeasonal,     nav_select("main_tabs", "Seasonal pattern"))
  observeEvent(input$goSearch,       nav_select("main_tabs", "search"))
  observeEvent(input$goTwoSites,     nav_select("main_tabs", "Two sites"))

  #====================================================================
  # SEARCH THE NETWORK: filters the precomputed in-memory index on each site's
  # MEDIAN (audit 2026-10-18 P2: the mean let one wet-season spike rank a site)
  #====================================================================
  # rows of the index for the currently-picked analyte (one row per site), with
  # the numbers the table shows (effort audit 2026-12, D1 and D4):
  #   med_show    the site median: each calendar month weighted equally (median_mb)
  #   med_sample  the plain sample median (cell hover)
  #   n_show, pb_show, mean_show, ymin_show  the same samples' n, below-DL share,
  #               mean and first year: for the July 2019 method-change nutrients,
  #               the samples from 2019-07-01 on (the *_post columns)
  # An index built before these columns existed falls back to the plain median.
  search_view <- function(r) {
    era <- if ("n_post" %in% names(r)) !is.na(r$n_post) else rep(FALSE, nrow(r))
    pick <- function(post, all) if (post %in% names(r)) ifelse(era, r[[post]], r[[all]]) else r[[all]]
    r$med_show   <- if ("median_mb" %in% names(r)) r$median_mb else r$median
    r$med_sample <- pick("median_post", "median")
    r$n_show     <- pick("n_post", "n")
    r$pb_show    <- pick("pct_below_post", "pct_below")
    r$mean_show  <- pick("mean_post", "mean")
    r$ymin_show  <- pick("year_min_post", "year_min")
    r$from_era   <- era
    r
  }
  search_analyte_rows <- reactive({
    req(!is.null(SEARCH_PS))
    a <- input$search_analyte
    if (is.null(a) || !nzchar(a)) return(search_view(SEARCH_PS[0, ]))
    search_view(SEARCH_PS[SEARCH_PS$analyte == a, , drop = FALSE])
  })

  # the analyte's real value range, to seed the threshold inputs in TRUE units
  search_range <- reactive({
    r <- search_analyte_rows()
    if (!nrow(r)) return(c(0, 1))
    v <- r$med_show[is.finite(r$med_show)]
    if (!length(v)) return(c(0, 1))
    range(v)
  })
  search_unit <- reactive({
    r <- search_analyte_rows()
    if (!nrow(r)) return("")
    r$pretty[1] %|na|% ""
  })
  # a tidy default + step for the numeric inputs
  .nice_step <- function(rng) {
    span <- diff(rng); if (!is.finite(span) || span <= 0) return(1)
    signif(span / 50, 1)
  }

  output$search_val1_ui <- renderUI({
    rng <- search_range(); u <- search_unit()
    lab <- tagList(bs_icon("123"), if (identical(input$search_op, "between")) " Low value" else " Value",
                   if (nzchar(u)) span(class = "scope-note", paste0(" (", u, ")")) else NULL)
    # start at the median of the site medians, so about half the network matches
    # (the midpoint of the range left one saline site matching for conductance)
    v <- search_analyte_rows()$med_show; v <- v[is.finite(v)]
    numericInput("search_val1", label = lab,
                 value = signif(if (length(v)) stats::median(v) else mean(rng), 3),
                 step = .nice_step(rng), width = "100%")
  })
  output$search_val2_ui <- renderUI({
    rng <- search_range(); u <- search_unit()
    numericInput("search_val2",
                 label = tagList(bs_icon("123"), " High value",
                                 if (nzchar(u)) span(class = "scope-note", paste0(" (", u, ")")) else NULL),
                 value = signif(rng[2], 3), step = .nice_step(rng), width = "100%")
  })

  # the matching rows, sorted, after applying threshold OR rank
  search_result <- reactive({
    r <- search_analyte_rows()
    if (!nrow(r)) return(r)
    mode <- input$search_mode %||% "threshold"
    if (identical(mode, "rank")) {
      r <- r[order(r$med_show, decreasing = identical(input$search_rank %||% "high", "high")), , drop = FALSE]
      return(r)
    }
    op <- input$search_op %||% "gt"
    v1 <- suppressWarnings(as.numeric(input$search_val1))
    if (length(v1) != 1 || !is.finite(v1)) return(r[0, ])   # wait for a value (NULL until bound)
    keep <- switch(op,
      gt = r$med_show >  v1,
      lt = r$med_show <  v1,
      between = {
        v2 <- suppressWarnings(as.numeric(input$search_val2))
        if (length(v2) != 1 || !is.finite(v2)) return(r[0, ])
        lo <- min(v1, v2); hi <- max(v1, v2)
        r$med_show >= lo & r$med_show <= hi
      })
    keep[is.na(keep)] <- FALSE
    r <- r[keep, , drop = FALSE]
    r[order(r$med_show, decreasing = TRUE), , drop = FALSE]
  })
  # the method-change note, above the table, for the nutrients it applies to
  output$search_note <- renderUI({
    r <- search_analyte_rows()
    if (!nrow(r) || !any(r$from_era)) return(NULL)
    div(class = "scope-note", style = "margin:.1rem 0 .5rem", bs_icon("journal-text"), " ", MEDIAN_ERA_NOTE)
  })

  output$search_summary <- renderText({
    if (is.null(SEARCH_PS)) return("Search index not available in this bundle.")
    tot <- nrow(search_analyte_rows()); n <- nrow(search_result())
    disp <- analyte_display(input$search_analyte %||% "")
    how <- if (SEARCH_MB) " · site medians, each calendar month weighted equally" else " · site medians"
    if (identical(input$search_mode %||% "threshold", "rank"))
      sprintf("%s site%s with %s on record%s", n, if (n == 1) "" else "s", disp, how)
    else
      sprintf("%s of %s sites match for %s%s", n, tot, disp, how)
  })

  output$search_empty <- renderUI({
    if (is.null(SEARCH_PS))
      return(div(class = "empty-note scope-note",
                 "The search index is not bundled with this version. Rebuild it with scripts/build_search_index.R."))
    if (nrow(search_result()) == 0) {
      msg <- if (identical(input$search_mode %||% "threshold", "threshold") && nzchar(input$search_analyte %||% ""))
        "No site's median meets that threshold. Try a wider value or the highest / lowest view."
      else "Pick an analyte to begin."
      return(div(class = "empty-note scope-note", bs_icon("inbox"), " ", msg))
    }
    NULL
  })

  output$search_table <- renderDT({
    r <- search_result()
    if (!nrow(r)) return(NULL)
    u <- r$pretty[1] %|na|% ""
    yr <- ifelse(is.finite(r$ymin_show) & is.finite(r$year_max),
                 ifelse(r$ymin_show == r$year_max, as.character(r$ymin_show),
                        paste0(r$ymin_show, "–", r$year_max)), "n/a")
    esc_site <- htmltools::htmlEscape(r$site, attribute = TRUE)
    btn <- sprintf(
      "<button class='btn btn-sm btn-outline-primary search-go' data-site='%s'>Go to site &rarr;</button>",
      esc_site)
    pb <- r$pb_show
    mostly_bdl <- is.finite(pb) & pb > 0.5
    fmt4 <- function(x) trimws(formatC(signif(x, 4), format = "fg", digits = 4))
    # the shown median carries the plain sample median as its hover text
    # a month-balanced median can fall among blank non-detects when under half
    # of all samples do (TSS at WLOU): "below DL", never "NA"
    med_txt <- ifelse(mostly_bdl, "mostly below DL",
                      ifelse(is.finite(r$med_show), fmt4(r$med_show), "below DL"))
    med_tip <- ifelse(is.finite(r$med_sample),
                      paste0("Sample median ", fmt4(r$med_sample), if (nzchar(u)) paste0(" ", u) else "",
                             " (each sample weighted equally)"),
                      "Sample median below the detection limit")
    df <- data.frame(
      Site    = sprintf("<a href='#' class='search-go-link' data-site='%s'><b>%s</b></a>",
                        esc_site, htmltools::htmlEscape(r$site)),
      Name    = r$siteName %|na|% r$site,
      State   = r$state %|na|% "n/a",
      # each value on its own: format() gave the whole column one style ("795.0", or 7.950e+02)
      Median  = sprintf("<span title='%s'>%s</span>", htmltools::htmlEscape(med_tip, attribute = TRUE),
                        htmltools::htmlEscape(med_txt)),
      Mean    = signif(r$mean_show, 4),
      n       = r$n_show,
      `below-DL` = ifelse(is.finite(pb), paste0(round(100 * pb), "%"), "n/a"),
      Years   = yr,
      ` `     = btn,
      .med    = r$med_show,                     # hidden: numeric sort key for Median
      .pb     = ifelse(is.finite(pb), pb, 0),   # hidden: drives the grey rows
      check.names = FALSE, stringsAsFactors = FALSE)
    names(df)[names(df) == "Mean"]   <- if (nzchar(u)) paste0("Mean (", u, ")") else "Mean"
    names(df)[names(df) == "Median"] <- if (nzchar(u)) paste0("Median (", u, ")") else "Median"
    # 0-based JS column indices (rownames = FALSE)
    j_med <- 3L; j_btn <- 8L; j_hid <- c(9L, 10L)
    # escape every column except the three that carry our own (escaped) HTML
    datatable(df, escape = setdiff(seq_len(ncol(df)), c(1L, j_med + 1L, j_btn + 1L)),
              rownames = FALSE, selection = "none",
              # at most one row per site (34): one scrolling list, no pager
              options = list(paging = FALSE, dom = "ft", order = list(), scrollX = TRUE,
                             columnDefs = list(
                               list(orderable = FALSE, targets = c(0L, j_btn)),
                               list(orderData = j_hid[1], targets = j_med),
                               list(visible = FALSE, targets = j_hid))),
              class = "compact stripe hover") |>
      formatStyle(".pb", target = "row", opacity = styleInterval(0.25 - 1e-9, c("1", "0.55")))
  }, server = FALSE)

  # Go-to-site jump (button OR site-code link) -> load from bundle, colour the
  # map by the analyte that was searched, and enter the loaded view (Overview).
  search_go <- function(site) {
    if (is.null(site) || length(site) != 1 || !(site %in% D$sites_meta$site)) return(invisible())
    a <- input$search_analyte
    if (!is.null(a) && nzchar(a) && a %in% site_present(site))
      updateSelectizeInput(session, "analyte_main", selected = a)
    rv$pendingSite <- site
    enter_site(site)
  }
  observeEvent(input$searchGo, search_go(input$searchGo))

  # ---- STARTUP RESOLVER (delighters 1 + 2, with precedence) -----------------
  # Fires ONCE on connect (input$wc_restore is set in the shiny:connected JS, so
  # clientData$url_search is ready by then). Precedence: a URL deep link wins over
  # a saved session; if neither resolves to a valid site, the splash stays.
  #   - URL ?site=&main=&sec=  -> land on Relationship (a link points at a compare)
  #   - localStorage wc_last   -> land on Overview      (resume = home base)
  # Every field is guarded so a hand-typed bad URL falls through to the splash
  # rather than erroring.
  observeEvent(input$wc_restore, once = TRUE, ignoreNULL = FALSE, {
    target <- NULL; land_tab <- "Overview"

    # (A) URL query params first
    q <- tryCatch(parseQueryString(session$clientData$url_search %||% ""),
                  error = function(e) list())
    if (!is.null(q$site) && q$site %in% D$sites_meta$site) {
      target   <- list(site = q$site, main = q$main, sec = q$sec, d1 = NULL, d2 = NULL)
      land_tab <- "Relationship"
    } else {
      # (B) else localStorage round-trip (a JSON string, or '' when absent)
      raw <- input$wc_restore
      if (!is.null(raw) && nzchar(raw)) {
        st <- tryCatch(jsonlite::fromJSON(raw), error = function(e) NULL)
        if (!is.null(st) && !is.null(st$site) && length(st$site) == 1 &&
            st$site %in% D$sites_meta$site) {
          target   <- list(site = st$site, main = st$main, sec = st$sec,
                           d1 = st$d1, d2 = st$d2)
          land_tab <- "Overview"
        }
      }
    }

    if (is.null(target)) return(invisible())   # nothing valid -> splash stays

    site <- target$site; pres <- site_present(site)
    # set the analyte pair ONLY where each is non-null AND present at this site
    if (!is.null(target$main) && length(target$main) == 1 &&
        nzchar(target$main) && target$main %in% pres)
      updateSelectizeInput(session, "analyte_main", selected = target$main)
    if (!is.null(target$sec) && length(target$sec) == 1 &&
        nzchar(target$sec) && target$sec %in% pres)
      updateSelectizeInput(session, "analyte_secondary", selected = target$sec)
    # (dates are not restored — a resumed/shared view lands on the site full span)
    auto_entered(TRUE)              # suppress the first-visit Welcome modal this load
    # a deep link already shows this site in the URL: no second history entry
    enter_site(site, tab = land_tab, push = is.null(q$site))
  })
}

shinyApp(ui, server)
