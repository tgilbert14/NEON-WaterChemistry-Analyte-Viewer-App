# Runtime bytes intentionally deployed to Posit Connect Cloud. Keep this list
# explicit: data/neon_swc_*.rds files are recoverability backups created during a
# full refresh, not application inputs, and must never be swept into a manifest.
# The climate driver card reads the shared climate layer (R/climate.R, which
# reads data/climate_aquatic.rds and data/driver_priors.csv) and the yearly
# feed data/annual_signals.rds. data/aquatic_settings.csv is the layer's record
# of each site's coordinates for tests/test_climate.R; the app does not read it.
WATER_RUNTIME_FILES <- c(
  "app.R",
  "helpers.R",
  "scripts/water_unit_contract.R",
  "R/climate.R",
  "data/annual_signals.rds",
  "data/climate_aquatic.rds",
  "data/codebook.csv",
  "data/driver_priors.csv",
  "data/neon_swc.rds",
  "data/search_index.rds",
  "www/dialog-focus.js",
  "www/pincards.js",
  "www/vendor/html-to-image-1.11.11.js"
)

water_runtime_files <- function(root = ".") {
  stopifnot(is.character(root), length(root) == 1L, nzchar(root),
            !anyDuplicated(WATER_RUNTIME_FILES))
  paths <- file.path(root, WATER_RUNTIME_FILES)
  missing <- WATER_RUNTIME_FILES[!file.exists(paths)]
  if (length(missing)) {
    stop(sprintf(
      "Missing required runtime file(s): %s",
      paste(missing, collapse = ", ")
    ), call. = FALSE)
  }
  not_files <- WATER_RUNTIME_FILES[file.info(paths)$isdir %in% TRUE]
  if (length(not_files)) {
    stop(sprintf(
      "Runtime allowlist path(s) are not files: %s",
      paste(not_files, collapse = ", ")
    ), call. = FALSE)
  }
  WATER_RUNTIME_FILES
}
