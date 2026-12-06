# The climate driver card's page text keeps each statistic on one line: every
# card line, the detail window's setting line (and the text after it) and its
# "in context" sentence pass through climate_nbsp() (R/climate.R, layer
# 2026-12-4) where app.R builds them into HTML, so a phone cannot break "r =",
# "p =" or a degree value from its number. The line under "Why this driver" and
# the waits are table text with no statistic and stay as they are.
# Read from app.R's parse tree; no app start. Fails on app.R before the change.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
repo_root <- if (length(file_arg)) {
  normalizePath(file.path(dirname(file_arg[[1]]), ".."), mustWork = TRUE)
} else {
  normalizePath(".", mustWork = TRUE)
}
exprs <- parse(file.path(repo_root, "app.R"), keep.source = FALSE)
check <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)
`%||%` <- function(a, b) if (is.null(a)) b else a

is_empty <- function(x) identical(x, quote(expr = ))
fn_name <- function(e) if (is.call(e)) paste(deparse(e[[1]]), collapse = "") else ""
text_of <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")
walk <- function(e, visit) {
  if (is.call(e)) {
    visit(e)
    for (i in seq_along(e)[-1]) if (!is_empty(e[[i]])) walk(e[[i]], visit)
  } else if (is.expression(e) || is.pairlist(e) || is.list(e)) {
    for (i in seq_along(e)) if (!is_empty(e[[i]])) walk(e[[i]], visit)
  }
}
find <- function(e, pred) {
  hits <- list()
  walk(e, function(call) if (pred(call)) hits[[length(hits) + 1L]] <<- call)
  hits
}
uses_nbsp <- function(e) length(find(e, function(x) fn_name(x) == "climate_nbsp")) > 0L
# the text a tags$p() or tags$b() prints: its arguments without a name
text_args <- function(call) {
  a <- as.list(call)[-1]
  nm <- names(a) %||% rep("", length(a))
  a[!nzchar(nm)]
}

# ---- the card: output$drv_card ---------------------------------------------------
card <- find(exprs, function(e) fn_name(e) %in% c("<-", "=") && identical(text_of(e[[2]]), "output$drv_card"))
check(length(card) == 1L, "app.R: expected one output$drv_card <- renderUI(...)")
lines <- find(card[[1]], function(e) fn_name(e) == "tags$p" && is.character(e$class) &&
                grepl("^drv-line drv-", e$class))
classes <- vapply(lines, function(e) e$class, "")
check(length(lines) == 5L,
      sprintf("output$drv_card: expected the five card lines (setting, driver, caveat, note, pixel caveat), found %d", length(lines)))
for (i in seq_along(lines)) {
  ta <- text_args(lines[[i]])
  check(length(ta) == 1L && fn_name(ta[[1]]) == "climate_nbsp",
        sprintf("output$drv_card: the %s line prints %s, not climate_nbsp(...): a phone can break r =, p = or a degree value from its number",
                classes[i], text_of(ta[[1]] %||% quote(NULL))))
}

# ---- the detail window: observeEvent(input$drv_detail, ...) -------------------------
detail <- find(exprs, function(e) fn_name(e) == "observeEvent" && identical(text_of(e[[2]]), "input$drv_detail"))
check(length(detail) == 1L, "app.R: expected one observeEvent(input$drv_detail, ...)")
d <- detail[[1]]

# the "in context" sentence (where the driest and wettest years sit in the record)
ctx <- find(d, function(e) fn_name(e) == "tags$p" && identical(e$class, "drv-modal-note") &&
              grepl("at the sampling point", text_of(e), fixed = TRUE))
check(length(ctx) == 1L, "the detail window: expected one \"... at the sampling point: ...\" sentence")
ta <- text_args(ctx[[1]])
check(length(ta) == 1L && fn_name(ta[[1]]) == "climate_nbsp",
      "the detail window: the \"in context\" sentence does not pass through climate_nbsp()")

# the setting line, in bold, and the text after it (where the site sits between settings)
setting_b <- find(d, function(e) fn_name(e) == "tags$b" && grepl("ln$setting", text_of(e), fixed = TRUE))
check(length(setting_b) == 1L, "the detail window: expected one tags$b(... ln$setting ...)")
ta <- text_args(setting_b[[1]])
check(length(ta) == 1L && identical(text_of(ta[[1]]), "climate_nbsp(ln$setting)"),
      "the detail window: the setting line is not tags$b(climate_nbsp(ln$setting))")
setting_p <- find(d, function(e) fn_name(e) == "tags$p" && grepl("ln$setting", text_of(e), fixed = TRUE))
check(length(setting_p) == 1L, "the detail window: expected one paragraph holding the setting line")
btw <- find(setting_p[[1]], function(e) fn_name(e) == "paste0" && grepl("between", text_of(e), fixed = TRUE))
check(length(btw) == 1L, "the detail window: expected the text after the setting line, paste0(\" \", between)")
wrapped_btw <- find(setting_p[[1]], function(e) fn_name(e) == "climate_nbsp" && grepl("between", text_of(e), fixed = TRUE))
check(length(wrapped_btw) == 1L,
      "the detail window: the text after the setting line (between) does not pass through climate_nbsp()")

# table text stays as it is: the "Why this driver" line, "What it waits for" and
# the no-driver wait hold no statistic (the layer's test fails if one gains one)
for (key in c("Why this driver", "Why no weather driver", "What it waits for", "drv-none-wait")) {
  p <- find(d, function(e) fn_name(e) == "tags$p" && grepl(key, text_of(e), fixed = TRUE))
  check(length(p) >= 1L, sprintf("the detail window: no paragraph found for \"%s\"", key))
  check(!any(vapply(p, uses_nbsp, logical(1))),
        sprintf("the detail window: \"%s\" is table text and takes no climate_nbsp() call", key))
}

cat(sprintf("test_climate_nbsp: OK (%d card lines, the detail's setting line, the text after it and the \"in context\" sentence pass through climate_nbsp(); the why and wait lines do not)\n",
            length(lines)))
