# Regression: wrap_plotly_label() gives the same lines in any locale.
# Under LANG=C (the locale of scripts/connect_runtime_smoke.sh) a " · " typed in
# helpers.R is unmarked while a title built in app.R is marked UTF-8, and
# strsplit() stopped on the mix: the Seasonal pattern chart showed "This view
# hit a snag" in the browser smoke. strwrap() also turned a µ into "<c2><b5>".
# The checks run in this session and again in a child R under LC_ALL=C.
# Offline; helpers.R only loads dplyr + tidyr.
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

u8 <- function(...) { x <- paste0(...); Encoding(x) <- "UTF-8"; x }
unmarked <- function(x) { Encoding(x) <- "unknown"; x }
dot <- intToUtf8(0xB7)
mu <- intToUtf8(0xB5)

cases <- list(
  list(label = "title split on its middle dots", width = 56,
       s = u8("Monthly climatology ", dot, " Specific Conductance (field) ", dot, " n = 240"),
       want = u8("Monthly climatology ", dot, " Specific Conductance (field)<br>n = 240"), lines = 2L),
  list(label = "axis title with a micro sign", width = 30,
       s = u8("Specific Conductance (field)  (", mu, "S/cm)"),
       want = u8("Specific Conductance (field)<br>(", mu, "S/cm)"), lines = 2L),
  list(label = "bold title keeps its tags", width = 34,
       s = u8("<b>Calcium ", dot, " seasonal cycle by month ", dot, " n = 168</b>"),
       want = u8("<b>Calcium ", dot, " seasonal cycle by month<br>n = 168</b>"), lines = 2L),
  list(label = "words inside one long segment", width = 20,
       s = "A plain ascii title that is long enough to wrap twice over",
       want = "A plain ascii title<br>that is long enough<br>to wrap twice over", lines = 3L),
  list(label = "a short label is unchanged", width = 56,
       s = u8("Ca ", dot, " n = 3"), want = u8("Ca ", dot, " n = 3"), lines = 1L),
  list(label = "a label with a break is unchanged", width = 10,
       s = "already<br>broken", want = "already<br>broken", lines = 1L)
)

failures <- character(0)
for (cs in cases) {
  for (input in list(cs$s, unmarked(cs$s))) {
    got <- tryCatch(wrap_plotly_label(input, cs$width),
                    error = function(e) list(text = paste("ERROR:", conditionMessage(e)), lines = NA))
    ok <- identical(charToRaw(got$text), charToRaw(cs$want)) && identical(got$lines, cs$lines)
    if (!ok) failures <- c(failures, sprintf("%s [%s]: got %s (%s lines)", cs$label,
                                             Encoding(input), got$text, got$lines))
  }
}
locale <- Sys.getlocale("LC_CTYPE")
if (length(failures)) {
  stop(sprintf("wrap_plotly_label under locale %s:\n%s", locale, paste(failures, collapse = "\n")),
       call. = FALSE)
}
cat(sprintf("wrap_plotly_label: %d cases pass under locale %s.\n", 2L * length(cases), locale))

if (!nzchar(Sys.getenv("WRAP_LABEL_CHILD"))) {
  out <- system2(file.path(R.home("bin"), "Rscript"),
                 c("--vanilla", shQuote(file.path(repo_root, "tests", "test_plotly_label_wrap.R"))),
                 env = c("LANG=C", "LC_ALL=C", "WRAP_LABEL_CHILD=1"), stdout = TRUE, stderr = TRUE)
  cat(out, sep = "\n")
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) stop("wrap_plotly_label checks failed under LC_ALL=C", call. = FALSE)
}
