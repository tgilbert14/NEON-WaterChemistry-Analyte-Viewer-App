args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
repo_root <- if (length(file_arg)) {
  normalizePath(file.path(dirname(file_arg[[1]]), ".."), mustWork = TRUE)
} else {
  normalizePath(".", mustWork = TRUE)
}

# The workflow's NEON watch reads config/neon-product-watch.json; the app cites
# helpers.R NEON_RELEASE_DOI and shows SAMPLING_NOTES. The three must agree, and
# every sampling note keeps the one-table contract (label, one sentence, source).
watch <- jsonlite::fromJSON(file.path(repo_root, "config", "neon-product-watch.json"),
                            simplifyVector = TRUE)
stopifnot(all(c("schema", "product", "source", "reviewed_at", "releases", "changelog")
              %in% names(watch)))
stopifnot(identical(watch$schema, "water-neon-product-watch-v1"))
stopifnot(identical(watch$product, "DP1.20093.001"))
stopifnot(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", watch$reviewed_at))
stopifnot(is.data.frame(watch$releases), all(c("release", "doi") %in% names(watch$releases)))
stopifnot(is.data.frame(watch$changelog),
          all(c("id", "issue_date", "disposition", "note") %in% names(watch$changelog)))
stopifnot(is.character(watch$changelog$id), !anyDuplicated(watch$changelog$id))
stopifnot(!anyDuplicated(watch$releases$release))

# Evaluate only the two contract assignments from helpers.R, so the test needs
# no app packages beyond tibble.
exprs <- parse(file.path(repo_root, "helpers.R"), keep.source = FALSE)
env <- new.env()
for (e in exprs) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("NEON_RELEASE_DOI", "SAMPLING_NOTES")) {
    eval(e, env)
  }
}
stopifnot(exists("NEON_RELEASE_DOI", env, inherits = FALSE),
          exists("SAMPLING_NOTES", env, inherits = FALSE))

doi <- env$NEON_RELEASE_DOI
stopifnot(identical(names(doi), watch$releases$release))
stopifnot(identical(unname(doi), watch$releases$doi))

notes <- env$SAMPLING_NOTES
# The one-table contract (EFFORT-BUILD-BRIEF section 6): fixed columns, a known
# kind and mark, a label of at most 40 characters, one sentence of at most 30
# words with no em dash, a source for every row, a URL for every change-log row.
stopifnot(identical(names(notes), c("id", "site", "analyte", "start", "end", "kind",
                                    "mark", "splits", "median_after", "label", "text",
                                    "source_label", "source_url")))
stopifnot(!anyDuplicated(notes$id), inherits(notes$start, "Date"),
          inherits(notes$end, "Date"), !anyNA(notes$start),
          all(is.na(notes$end) | notes$end >= notes$start),
          all(notes$kind %in% c("design", "gap", "site", "method")),
          all(notes$mark %in% c("line", "band", "none")),
          all(!is.na(notes$end[notes$mark == "band"])),
          is.logical(notes$splits), is.logical(notes$median_after),
          !anyNA(notes$splits), !anyNA(notes$median_after),
          all(nchar(notes$label) <= 40), all(nzchar(notes$label)),
          all(nzchar(notes$source_label)))
words <- lengths(strsplit(trimws(notes$text), "\\s+"))
if (any(words > 30)) stop("sampling note over 30 words: ", paste(notes$id[words > 30], collapse = ", "))
one_sentence <- !grepl("[.!?] +[A-Z]", notes$text) & grepl("[.]$", notes$text)
if (!all(one_sentence)) stop("sampling note is not one sentence: ", paste(notes$id[!one_sentence], collapse = ", "))
if (any(grepl("\u2014", paste(notes$label, notes$text)))) stop("em dash in a sampling note")
logged <- notes[!startsWith(notes$id, "bundle-"), , drop = FALSE]
stopifnot(nrow(logged) > 0, all(startsWith(logged$source_url, "https://data.neonscience.org/")),
          identical(logged$source_label, paste("NEON change log", logged$id)))
# the disposition follows the row's scope: a site list, else an analyte list, else the network
scope <- ifelse(logged$site != "all", "site", ifelse(logged$analyte != "all", "analyte", "network"))
for (i in seq_len(nrow(logged))) {
  hit <- watch$changelog[watch$changelog$id == logged$id[[i]], , drop = FALSE]
  if (nrow(hit) != 1L) stop("SAMPLING_NOTES id ", logged$id[[i]], " is not in the change-log watch list")
  want <- paste0(scope[[i]], "-note")
  if (!identical(hit$disposition, want)) {
    stop("change-log id ", logged$id[[i]], " has disposition ", hit$disposition, ", expected ", want)
  }
}

cat("NEON product watch contract passed.\n")
