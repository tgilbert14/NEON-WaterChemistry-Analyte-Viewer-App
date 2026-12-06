# ===========================================================================
# build_annual_signals.R: writes data/annual_signals.rds, the yearly
# water-chemistry signals (contract neon-annual-signals-v1) that the app's
# climate driver card reads and the NEON Cross-Product Response Atlas can read.
#
# Reads the COMMITTED bundle (data/neon_swc.rds); no NEON request and no token.
# The rules are in scripts/annual_signals.R. The feed carries no build date, so
# the same bundle always gives the same content; tests/test_annual_signals.R
# rebuilds it and fails when the committed file differs. The script refuses to
# write a feed that breaks the contract.
#
# Re-run after the bundle changes (the refresh workflow does):
#   Rscript --vanilla scripts/build_annual_signals.R            # data/annual_signals.rds
#   Rscript --vanilla scripts/build_annual_signals.R <out.rds>  # anywhere else
# ===========================================================================

args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args_all[grepl("^--file=", args_all)])
repo_root <- if (length(file_arg)) {
  normalizePath(file.path(dirname(file_arg[[1]]), ".."), mustWork = TRUE)
} else {
  normalizePath(".", mustWork = TRUE)
}
args <- commandArgs(trailingOnly = TRUE)
OUT <- if (length(args) && nzchar(args[1])) {
  normalizePath(args[1], mustWork = FALSE)
} else {
  file.path(repo_root, "data", "annual_signals.rds")
}
if (length(args) > 1L) stop("one optional argument only: the path to write", call. = FALSE)
setwd(repo_root)

suppressMessages({ library(dplyr); library(tidyr) })
source("helpers.R")
source(file.path("scripts", "annual_signals.R"))

bundle_path <- file.path("data", "neon_swc.rds")
if (!file.exists(bundle_path)) stop("data/neon_swc.rds is missing; the feed is built from it", call. = FALSE)
sig <- annual_signals_build(readRDS(bundle_path))
bad <- annual_signals_contract_problems(sig)
if (length(bad))
  stop("the feed breaks contract ", ANNUAL_SIGNALS_CONTRACT, ": ", paste(bad, collapse = "; "), call. = FALSE)
saveRDS(sig, OUT, compress = "xz")

usable <- !sig$thin & is.finite(sig$value)
cat(sprintf(paste0("Wrote %s: %d rows, %d sites, water years %d to %d, data through %s; ",
                   "%d thin rows; usable water years %s.\n"),
            OUT, nrow(sig), length(unique(sig$site)), min(sig$year), max(sig$year),
            attr(sig, "data_through"), sum(sig$thin),
            paste(sprintf("%s %d", names(ANNUAL_SIGNALS_ANALYTE),
                          vapply(names(ANNUAL_SIGNALS_ANALYTE), function(s) sum(usable & sig$signal == s),
                                 integer(1))), collapse = ", ")))
