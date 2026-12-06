args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
repo_root <- if (length(file_arg)) {
  normalizePath(file.path(dirname(file_arg[[1]]), ".."), mustWork = TRUE)
} else {
  normalizePath(".", mustWork = TRUE)
}

# 2026-12-05: a tab chosen just as a site finished loading was switched back.
# enter_site() queues nav_select("main_tabs", tab) for the end of the flush, but
# shinyjs messages go out at once: the tabs showed and the working veil cleared
# before the switch landed, so the switch undid the person's choice. The reveal
# now waits for the flush (session$onFlushed). A load whose site input keeps its
# value (a deep link to the default site) raised the veil only because the select
# binding fires shiny:inputchanged on every update; the reveal now raises it
# itself in that case and clears it after the next flush.
# scripts/check_tab_after_load.mjs is the browser check for the same thing.
exprs <- parse(file.path(repo_root, "app.R"), keep.source = FALSE)

is_empty <- function(x) identical(x, quote(expr = ))
fn_name <- function(e) paste(deparse(e[[1]]), collapse = "")
# Visit every call under `e`, handing the visitor the call and its ancestors.
walk <- function(e, visit, path = list()) {
  if (is.call(e)) {
    visit(e, path)
    for (i in seq_along(e)[-1]) if (!is_empty(e[[i]])) walk(e[[i]], visit, c(path, list(e)))
  } else if (is.expression(e) || is.pairlist(e) || is.list(e)) {
    for (i in seq_along(e)) if (!is_empty(e[[i]])) walk(e[[i]], visit, path)
  }
}
find <- function(e, pred) {
  hits <- list()
  walk(e, function(call, path) if (pred(call)) hits[[length(hits) + 1L]] <<- list(call = call, path = path))
  hits
}
str_args <- function(call) unlist(Filter(is.character, as.list(call)[-1]))

def <- find(exprs, function(e) fn_name(e) %in% c("<-", "=") &&
              identical(e[[2]], as.name("enter_site")) && is.call(e[[3]]) &&
              identical(e[[3]][[1]], as.name("function")))
if (length(def) != 1L) stop("app.R: expected one enter_site <- function(...) definition, found ", length(def), call. = FALSE)
body <- def[[1]]$call[[3]][[3]]
stmts <- as.list(body)[-1]

is_nav <- function(e) is.call(e) && fn_name(e) == "nav_select" && identical(str_args(e)[1], "main_tabs")
is_flushed <- function(e) is.call(e) && fn_name(e) == "session$onFlushed"
i_nav <- which(vapply(stmts, is_nav, logical(1)))
i_flush <- which(vapply(stmts, is_flushed, logical(1)))
if (length(i_nav) != 1L) stop("enter_site(): expected one nav_select(\"main_tabs\", ...) statement", call. = FALSE)
if (length(i_flush) != 1L) stop("enter_site(): the reveal must sit in one session$onFlushed(...) statement", call. = FALSE)
if (i_flush < i_nav) stop("enter_site(): session$onFlushed() must come after nav_select(\"main_tabs\", ...)", call. = FALSE)
flushed <- stmts[[i_flush]]
if (!isTRUE(flushed$once)) stop("enter_site(): the reveal's session$onFlushed() needs once = TRUE", call. = FALSE)

# Every hide/show of the splash, the tabs and the splash guide is inside that callback.
for (id in c("splash", "mainTabsWrap", "splashGuide")) {
  is_reveal <- function(e) fn_name(e) %in% c("shinyjs::hide", "shinyjs::show", "hide", "show") &&
    identical(str_args(e)[1], id)
  all_hits <- length(find(body, is_reveal))
  in_cb <- length(find(flushed, is_reveal))
  if (all_hits == 0L) stop("enter_site(): no shinyjs call for #", id, call. = FALSE)
  if (in_cb != all_hits)
    stop("enter_site(): #", id, " is shown or hidden outside session$onFlushed(), before the tab switch lands",
         call. = FALSE)
}

# The same-site reveal raises the veil and clears it after the next flush.
runjs_with <- function(js) function(e) fn_name(e) %in% c("shinyjs::runjs", "runjs") &&
  any(grepl(js, str_args(e), fixed = TRUE))
on <- find(flushed, runjs_with("wcVeilOn"))
if (length(on) != 1L) stop("enter_site(): the reveal must raise the working veil when the site input does not change", call. = FALSE)
guard <- Filter(function(a) fn_name(a) == "if", on[[1]]$path)
if (!length(guard)) stop("enter_site(): the reveal raises the veil on every load; it should only when the site input does not change", call. = FALSE)
cond <- guard[[length(guard)]][[2]]
if (is.name(cond)) {
  set <- Filter(function(s) is.call(s) && fn_name(s) %in% c("<-", "=") && identical(s[[2]], cond), stmts)
  if (length(set) == 1L) cond <- set[[1]][[3]]
}
cond_txt <- paste(deparse(cond), collapse = " ")
if (!grepl("loaded()", cond_txt, fixed = TRUE) || !grepl("input$site", cond_txt, fixed = TRUE))
  stop("enter_site(): the veil-on-reveal guard should read loaded() and input$site, got: ", cond_txt, call. = FALSE)
off <- Filter(function(h) any(vapply(h$path, function(a) is_flushed(a) && !identical(a, flushed), logical(1))),
              find(flushed, runjs_with("wcVeilOff")))
if (length(off) != 1L) stop("enter_site(): a veil raised by the reveal must be cleared by a nested session$onFlushed()", call. = FALSE)
nested <- Filter(function(a) is_flushed(a) && !identical(a, flushed), off[[1]]$path)
if (!isTRUE(nested[[1]]$once)) stop("enter_site(): the nested session$onFlushed() needs once = TRUE", call. = FALSE)

cat("Tab-after-load guard passed: the reveal waits for the flush, and a same-site load raises and clears the veil.\n")

# 2026-12-06: the veil still cleared at the idle Shiny sends just before a flush.
# A Search "Go to site" click raised it, and that idle cleared it before the
# switch to Overview landed (a tab chosen then was switched back); and every
# load said ready before the context band named the new site. A site load now
# holds the veil: enter_site() sends wcVeilHold at once (before that idle), the
# reveal callback sends wcVeilFlushed, the browser waits for the band to name the
# site, pings, and the server answers from session$onFlushed(); the idle listener
# leaves a held veil alone. At the end, focus goes to the band unless the person
# is on a visible control. And narrow() changes only with phone versus desktop:
# as a plain reactive over client_w it re-ran the picker's marker redraw on every
# synthetic resize, closing a popup opened in the second after "Change site".
# The ready signal now waits for the band, which showed a phone bug: a flush
# Shiny's client refused left the band on the old site (see the last check).
deparsed <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")
is_runjs_with <- function(js) function(e) fn_name(e) %in% c("shinyjs::runjs", "runjs") &&
  grepl(js, deparsed(e), fixed = TRUE)
i_hold <- which(vapply(stmts, function(s) is.call(s) && is_runjs_with("wcVeilHold(")(s), logical(1)))
if (length(i_hold) != 1L || i_hold > i_nav)
  stop("enter_site(): send wcVeilHold once, at once and before nav_select(\"main_tabs\", ...), so it beats the idle before the flush", call. = FALSE)
if (length(find(flushed, is_runjs_with("wcVeilFlushed("))) != 1L)
  stop("enter_site(): the reveal callback must tell the browser the switch has landed (wcVeilFlushed)", call. = FALSE)
pings <- find(exprs, function(e) fn_name(e) == "observeEvent" && length(e) >= 3L &&
                identical(deparsed(e[[2]]), "input$wc_ready_ping"))
if (length(pings) != 1L || length(find(pings[[1]]$call[[3]], function(e) is_flushed(e) &&
                                       length(find(e, is_runjs_with("wcVeilPong("))) == 1L)) != 1L)
  stop("app.R: answer input$wc_ready_ping with wcVeilPong from session$onFlushed(), after the flush", call. = FALSE)

src <- paste(readLines(file.path(repo_root, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
js_rules <- c(
  "the shiny:idle listener must leave a held veil alone" =
    "shiny:idle', function\\(\\)\\{ if \\(window\\.wcVeilOff && !window\\.wcHold\\) wcVeilOff\\(\\);",
  "wcVeilOff() must end a hold (the 30 s safety ends it too)" =
    "function wcVeilOff\\(\\)\\{ wcHold=null;",
  "the hold must wait for the context band to name the site" =
    "function wcVeilSettle\\(\\)\\{\\s*if\\(!wcHold \\|\\| !wcHold\\.flushed \\|\\| wcHold\\.ping \\|\\| !wcBandNames\\(wcHold\\.site\\)\\) return;",
  "wcBandNames() must read the band's site code" =
    "function wcBandNames\\(site\\)\\{ var c=document\\.querySelector\\('#context_band \\.cb-site-code'\\);",
  "a MutationObserver on the band must call wcVeilSettle()" =
    "getElementById\\('context_band'\\);[^}]*MutationObserver\\(function\\(\\)\\{ if \\(window\\.wcVeilSettle\\) wcVeilSettle\\(\\); \\}\\)",
  "the pong must clear the veil, then move focus" =
    "function wcVeilPong\\(n\\)\\{ if\\(!wcHold \\|\\| wcHold\\.ping!==n\\) return; wcVeilOff\\(\\); wcFocusBand\\(\\); \\}",
  "focus goes to the band's own div (its output container has display: contents)" =
    "function wcFocusBand\\(\\)\\{\\s*var b=document\\.querySelector\\('#context_band \\.context-band'\\);",
  "focus stays on a visible control outside the splash" =
    "a\\.getClientRects\\(\\)\\.length>0 && !\\(a\\.closest && \\(a\\.closest\\('#splash'\\)",
  "the focus move must not scroll" = "b\\.focus\\(\\{preventScroll:true\\}\\)")
for (rule in names(js_rules))
  if (!grepl(js_rules[[rule]], src, perl = TRUE)) stop("app.R veil script: ", rule, call. = FALSE)

narrow_def <- find(exprs, function(e) fn_name(e) %in% c("<-", "=") && identical(e[[2]], as.name("narrow")))
if (length(narrow_def) != 1L || grepl("reactive(", deparsed(narrow_def[[1]]$call[[3]]), fixed = TRUE) ||
    !grepl("narrow_now <- reactiveVal(", src, fixed = TRUE) ||
    !grepl("observeEvent(input$client_w, narrow_now(", src, fixed = TRUE))
  stop("app.R: narrow() must change only with phone versus desktop (a reactiveVal set from input$client_w), ",
       "not re-run its readers on every resize event", call. = FALSE)

# An observer that sets a reactiveVal the outputs read runs before the outputs
# (priority above 0). Run after them, it invalidated outputs that had just run in
# the same flush; on a phone the splash's map_hint, hidden in the same message,
# was then sent with its earlier value, and Shiny's client refused the whole
# flush, leaving the band and the Overview on the site just left. The climate
# card's setter (2026-12-06) is the same pattern: drv_card and drv_scatter read
# drv_resp() and input$site.
for (rv in list(c("input$dates", "dates_owner"), c("input$client_w", "narrow_now"),
                c("list(input$site, main_a())", "drv_resp"))) {
  obs <- find(exprs, function(e) fn_name(e) == "observeEvent" && length(e) >= 3L &&
                identical(deparsed(e[[2]]), rv[[1]]) && grepl(paste0(rv[[2]], "("), deparsed(e[[3]]), fixed = TRUE))
  prio <- if (length(obs) == 1L) obs[[1]]$call$priority else NULL
  if (!is.numeric(prio) || length(prio) != 1L || !(prio > 0))
    stop("app.R: observeEvent(", rv[[1]], ", ", rv[[2]], "(...)) must run before the outputs (priority above 0)", call. = FALSE)
}

cat("Ready-hold guard passed: the hold beats the idle, waits for the band and a ping, focus goes to the band, narrow() changes only on a real switch, and the reactiveVal setters run before the outputs.\n")
