# ===========================================================================
# write_manifest.R — (re)generate manifest.json for Posit Connect Cloud.
#
# RUN THIS after ANY change to a committed runtime file, then COMMIT
# manifest.json. Connect Cloud reads the committed manifest, so stale file
# checksums can serve yesterday's data. The committed package-lock fixture is
# an explicit release lock: ordinary data rebuilds preserve it byte-for-byte.
# A dependency change therefore requires a separately reviewed fixture update.
#
#   Rscript --vanilla scripts/write_manifest.R
#       Fresh file checksums; package records copied from the lock
#       (config/connect-manifest-packages-v1.json).
#   MANIFEST_PACKAGES=installed Rscript --vanilla scripts/write_manifest.R
#       Package records taken from the library R is running on, in the lock's
#       record form. ci/app.conf sets this for the ci/ scripts, so check
#       compares the committed manifest with what it installed.
#   Rscript --vanilla scripts/write_manifest.R --relock
#       Copy manifest.json's package records into the lock. Use it after
#       committing the manifest a check run generated (DEPLOY.md, "Changing a
#       package").
#
# This app is a single-file Shiny app (app.R) + helpers.R + the committed data
# bundle. appFiles is scoped to exactly those runtime files so the deploy stays
# lean. The heavy pull/build packages neonUtilities and arrow are never
# referenced at runtime and must never appear in the manifest. data.table is a
# genuine plotly runtime dependency and is expected.
# ===========================================================================
if (!requireNamespace("jsonlite", quietly = TRUE))  stop("install.packages('jsonlite') first")

args <- commandArgs(trailingOnly = TRUE)
relock <- identical(args, "--relock")
if (length(args) && !relock) {
  stop("usage: Rscript --vanilla scripts/write_manifest.R [--relock]", call. = FALSE)
}
from_library <- identical(Sys.getenv("MANIFEST_PACKAGES"), "installed")

lock_path <- file.path("config", "connect-manifest-packages-v1.json")
snapshot <- "https://packagemanager.posit.co/cran/__linux__/jammy/2026-07-15"

record_field <- function(packages, field) {
  vapply(
    packages,
    function(record) {
      value <- field(record)
      if (is.null(value)) "" else value
    },
    character(1)
  )
}

# The form every lock record has: a standard CRAN record at the dated snapshot.
require_lock_records <- function(packages, what) {
  sources <- record_field(packages, function(record) record$Source)
  remote_types <- record_field(packages, function(record) record$description$RemoteType)
  repositories <- record_field(packages, function(record) record$Repository)
  remote_repositories <- record_field(packages, function(record) record$description$RemoteRepos)
  versions <- record_field(packages, function(record) record$description$Version)
  remote_shas <- record_field(packages, function(record) record$description$RemoteSha)
  standard <- remote_types == "standard"
  if (length(packages) != 103L ||
      any(sources != "CRAN") ||
      any(remote_types == "url") ||
      any(repositories != snapshot) ||
      any(remote_repositories != snapshot) ||
      any(standard & remote_shas != versions)) {
    stop(sprintf("%s must contain 103 exact, dated, standard CRAN records.", what),
         call. = FALSE)
  }
  if (!identical(packages$terra$description$Version, "1.8-50")) {
    stop(sprintf("%s must retain terra 1.8-50 for GDAL 3.4 compatibility.", what),
         call. = FALSE)
  }
  # neonUtilities and arrow pull the data. Only scripts/ uses them, never the
  # running app, so they are never published.
  banned <- c("neonUtilities", "arrow")
  hit <- banned[tolower(banned) %in% tolower(names(packages))]
  if (length(hit)) {
    stop(sprintf("%s lists data-pull package(s) the running app never uses: %s.",
                 what, paste(hit, collapse = ", ")), call. = FALSE)
  }
  invisible(packages)
}

# ---- --relock: manifest.json's package records become the lock --------------
if (relock) {
  manifest <- jsonlite::fromJSON("manifest.json", simplifyVector = FALSE)
  if (!identical(manifest$platform, "4.5.2")) {
    stop(sprintf("manifest.json was built on R %s; the lock is for R 4.5.2.",
                 manifest$platform), call. = FALSE)
  }
  require_lock_records(manifest$packages, "manifest.json")
  head_commit <- suppressWarnings(system2(
    "git", c("rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE
  ))
  if (length(head_commit) != 1L || !grepl("^[0-9a-f]{40}$", head_commit)) {
    stop("--relock records the commit the package list came from; run it in the git checkout.",
         call. = FALSE)
  }
  jsonlite::write_json(
    list(
      schema_version = 1L, platform = "4.5.2", locale = "C",
      repository = snapshot, source_commit = head_commit,
      packages = manifest$packages
    ),
    lock_path, auto_unbox = TRUE, pretty = TRUE, null = "null"
  )
  cat(sprintf(
    "Locked %d package records from manifest.json (package list at %s). Commit %s and manifest.json together.\n",
    length(manifest$packages), substr(head_commit, 1, 7), lock_path
  ))
  quit(save = "no", status = 0)
}

if (!requireNamespace("rsconnect", quietly = TRUE)) stop("install.packages('rsconnect') first")

source(file.path("scripts", "runtime_manifest_files.R"), local = TRUE)
app_files <- water_runtime_files()

if (!file.exists(lock_path)) {
  stop("The reviewed Connect package-lock fixture is missing.", call. = FALSE)
}

locked <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)
if (!identical(locked$schema_version, 1L) ||
    !identical(locked$platform, "4.5.2") ||
    !identical(locked$locale, "C") ||
    !identical(locked$repository, snapshot) ||
    !is.character(locked$source_commit) ||
    !grepl("^[0-9a-f]{40}$", locked$source_commit) ||
    !length(locked$packages)) {
  stop("The reviewed Connect package-lock fixture metadata is invalid.",
       call. = FALSE)
}
require_lock_records(locked$packages, "The reviewed Connect lock")
locked_names <- sort(names(locked$packages))

# Generate fresh file checksums and independently discover the packages the
# runtime files need from the library R is running on.
rsconnect::writeManifest(appDir = ".", appPrimaryDoc = "app.R", appFiles = app_files)
generated <- jsonlite::fromJSON("manifest.json", simplifyVector = FALSE)
generated_names <- sort(names(generated$packages))

if (from_library) {
  # Record what is installed, in the lock's form: the package and its version
  # come from the library; the source is the dated snapshot every install
  # resolves from (ci/app.conf), whichever way the package reached the library.
  generated$packages <- lapply(
    stats::setNames(names(generated$packages), names(generated$packages)),
    function(name) {
      description <- generated$packages[[name]]$description
      by_installer <- !is.null(description$RemoteType)
      description <- description[!grepl("^Remote", names(description))]
      if (by_installer) {
        description$RemoteType <- "standard"
        description$RemotePkgRef <- name
        description$RemoteRef <- name
      }
      description$RemoteRepos <- snapshot
      if (by_installer) description$RemoteSha <- description$Version
      list(Source = "CRAN", Repository = snapshot, description = description)
    }
  )
  generated$locale <- locked$locale
  locked_versions <- record_field(locked$packages, function(record) record$description$Version)
  installed_versions <- record_field(generated$packages, function(record) record$description$Version)
  same <- identical(generated_names, locked_names) &&
    identical(unname(installed_versions[locked_names]), unname(locked_versions[locked_names]))
  cat(sprintf(
    "Refreshed %d runtime checksums and recorded %d installed packages (%s the reviewed Connect lock).\n",
    length(app_files), length(generated_names),
    if (same) "the same names and versions as" else "DIFFERENT from"
  ))
} else {
  # Refuse dependency drift, then restore the reviewed package metadata.
  if (!identical(generated_names, locked_names)) {
    added <- setdiff(generated_names, locked_names)
    removed <- setdiff(locked_names, generated_names)
    stop(sprintf(
      paste0("Runtime dependency-name drift requires a separately reviewed Connect lock update. ",
             "Added: %s; removed: %s"),
      if (length(added)) paste(added, collapse = ", ") else "<none>",
      if (length(removed)) paste(removed, collapse = ", ") else "<none>"
    ), call. = FALSE)
  }
  generated$packages <- locked$packages
  generated$platform <- locked$platform
  generated$locale <- locked$locale
  cat(sprintf(
    "Refreshed %d runtime checksums and preserved %d reviewed Connect package records.\n",
    length(app_files), length(locked_names)
  ))
}
jsonlite::write_json(
  generated, "manifest.json", auto_unbox = TRUE, pretty = TRUE, null = "null"
)

# ---- HARD GATE: a leaked heavy package must never commit silently ----------
# neonUtilities + arrow are the data-PULL packages: they are referenced ONLY in
# scripts/ (the cache build), never at runtime, so they must NEVER appear in the
# manifest. If either leaks, stop() with a non-zero error.
#
# data.table is NOT gated: it is a genuine runtime Import of plotly (the charting
# engine), so it legitimately appears in the manifest — exactly as in the
# gold-standard sibling manifests (Mosquito Pulse, Driver Cascade both ship it
# via plotly). Gating it would diverge from the suite and risk a restore failure.
m    <- jsonlite::fromJSON("manifest.json")
pkgs <- names(m$packages)
cat(sprintf("manifest.json written: %d packages.\n", length(pkgs)))
banned <- c("neonUtilities", "arrow")
hit <- banned[tolower(banned) %in% tolower(pkgs)]
if (length(hit)) {
  stop(sprintf("manifest.json LEAKED data-pull package(s): %s — the deploy would be heavy. These are scripts-only; remove the runtime reference, then re-run.",
               paste(hit, collapse = ", ")))
}
if ("data.table" %in% pkgs)
  cat("Note: data.table present (a genuine plotly runtime dependency — expected, matches the suite).\n")
cat("Good: no neonUtilities / arrow in the manifest (lean deploy).\n")
