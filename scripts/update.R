#!/usr/bin/env Rscript
# scripts/update.R: CRAN archived-packages catalog builder.
#
# Fetches the CRAN archive.rds and the current-packages list, identifies
# packages that are currently archived (in archive.rds but absent from the live
# CRAN listing), and writes a SQLite catalog plus a JSON manifest to out_dir.
# It also records the exact size, mtime and MD5 of every source tarball in
# cran_tarballs, carried forward from the prior published database, and
# downloads a share of the files not hashed yet to record their MD5 and SHA-256.
#
# run_update(io, out_dir, force_full) takes an injectable io for offline testing.
# default_io() (in helpers.R) supplies the real network fetchers. min_current and
# min_archive set the fetch-sanity floor below which a fetch is presumed truncated
# and run_update() aborts rather than overwriting good data.
#
# Usage:
#   Rscript scripts/update.R [out_dir] [--bootstrap]
#
# --bootstrap sets force_full = TRUE (regenerate even if fingerprint unchanged).

options(timeout = 600)

suppressPackageStartupMessages({
  library(RSQLite)
  library(jsonlite)
  library(digest)
})

.this_file <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of) && nzchar(of)) return(normalizePath(of))
  }
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(f) == 1L && nzchar(f)) return(normalizePath(f))
  NA_character_
}
.script_dir <- { tf <- .this_file(); if (!is.na(tf)) dirname(tf) else "scripts" }
if (!exists("build_archive", mode = "function")) {
  source(file.path(.script_dir, "config.R"))
  source(file.path(.script_dir, "helpers.R"))
}
if (!exists("read_dictionary", mode = "function")) {
  source(file.path(.script_dir, "dictionary.R"))
}

iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---------------------------------------------------------------------------
# run_update
# ---------------------------------------------------------------------------

run_update <- function(io, out_dir, force_full = FALSE,
                       min_current = CURRENT_PKGS_FLOOR,
                       min_archive = ARCHIVE_LIST_FLOOR,
                       live_floor = CRAN_LIVE_FLOOR,
                       archive_floor = CRAN_ARCHIVE_FLOOR,
                       hash_max_files = TARBALL_HASH_MAX_FILES,
                       hash_deadline = NULL,
                       dictionary_csv = file.path(.script_dir, "..", "dictionary.csv")) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  # 1. Fetch data sources via injectable io
  archive_list <- io$archive_rds()
  current_pkgs <- io$current_packages()
  reasons      <- io$removal_reasons()
  history_map  <- if (is.function(io$removal_history)) io$removal_history() else list()

  # Fetch-sanity guard (skipped for an explicit bootstrap/force).
  if (!isTRUE(force_full)) {
    if (length(current_pkgs) < min_current) {
      stop(sprintf("current_packages returned %d (< %d): presumed truncated fetch; aborting.",
                   length(current_pkgs), min_current))
    }
    if (length(archive_list) < min_archive) {
      stop(sprintf("archive_rds returned %d packages (< %d): presumed truncated fetch; aborting.",
                   length(archive_list), min_archive))
    }
  }

  # 2. Build the archived-package table, event log, and durable episode history
  archive_df <- build_archive(archive_list, current_pkgs, reasons)
  events_df  <- build_archive_events(archive_list, current_pkgs)
  history_df <- build_archive_history(archive_df, history_map)
  lineage_df <- if (is.function(io$packages_dcf)) build_archive_lineage(io$packages_dcf()) else build_archive_lineage(NULL)

  # 3. Compute a stable fingerprint over the archived set: SHA-256 hash of the
  #    sorted "package:archived_on" pairs joined by commas. If the archived set
  #    or any package's last-archived date changes, the fingerprint changes.
  #    Hashing keeps the stored value a fixed 64-char hex string regardless of
  #    how many packages are in the archive.
  raw_pairs <- paste(sort(paste0(archive_df$package, ":", archive_df$archived_on)), collapse = ",")
  archive_fingerprint <- digest::digest(raw_pairs, algo = "sha256", serialize = FALSE)

  # 4. Load the prior manifest from out_dir for change detection (cold start
  #    is handled gracefully: missing manifest => prev_fingerprint is "").
  manifest_path    <- file.path(out_dir, "manifest.json")
  prev_manifest    <- tryCatch({
    if (file.exists(manifest_path)) jsonlite::read_json(manifest_path) else list()
  }, error = function(e) list())
  prev_fingerprint <- prev_manifest$source$archive_fingerprint %||% ""

  changed <- isTRUE(force_full) || (archive_fingerprint != prev_fingerprint)

  # 5. Export database (always written, even when changed=FALSE, to ensure the
  #    DB is present and consistent with the current data).
  db_path <- file.path(out_dir, DB_FILENAME)
  export_archive(db_path, archive_df, events_df, history_df, lineage_df)

  # Append-only cran_names_all: union archive + live names, gated against a
  # partial fetch, folded into the prior published table.
  n_live        <- length(current_pkgs)
  n_arch        <- length(archive_list)
  names_gate_ok <- names_size_ok(n_live, n_arch, live_floor, archive_floor)
  prior         <- tryCatch(io$prev_names(), error = function(e) NULL)
  names_healthy <- !is.null(prior)   # NULL means prev_names threw: prior is UNREACHABLE
  n_names <- NA_integer_
  now_stamp <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
  if (!names_healthy) {
    # A transient prior-fetch failure must never cold-start and reset first_seen.
    message("prior cran_names_all unreachable; skipping the names write this run")
  } else if (names_gate_ok) {
    merged <- merge_names_all(prior, build_names_all(archive_list, current_pkgs), now_stamp)
    con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
    # Disconnect as soon as the write is done (not deferred to function exit) so
    # the DB has no open handle when the integrity core hashes its bytes below.
    tryCatch(export_names_all(con, merged),
             finally = RSQLite::dbDisconnect(con))
    n_names <- nrow(merged)
  } else if (nrow(prior) > 0L) {
    message("names size gate failed (live=", n_live, ", archive=", n_arch,
            "); reusing the prior cran_names_all")
    con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
    tryCatch(export_names_all(con, prior),
             finally = RSQLite::dbDisconnect(con))
    n_names <- nrow(prior)
  }

  # cran_tarballs carries state from the prior database, so it is written only
  # when that database was reachable.
  tarballs <- if (names_healthy) {
    update_tarballs(io, db_path, archive_list, now_stamp, min_current, min_archive)
  } else {
    list(state = "skipped", n_tarballs = NA, revisions_new = NA, error = NA_character_)
  }

  # Hash files that have no SHA-256 yet into the table just written, within this
  # run's budget. Each batch is stored as it finishes.
  no_hashes <- function(stop) {
    list(hashed = NA, to_hash = NA, mismatches = NA, failures = NA, stop = stop)
  }
  hashes <- if (!is.na(tarballs$n_tarballs) && is.function(io$fetch_tarballs)) {
    tryCatch(
      hash_tarballs(db_path, io$fetch_tarballs,
                    deadline = if (is.null(hash_deadline)) tarball_hash_deadline() else hash_deadline,
                    max_files = hash_max_files),
      error = function(e) {
        message("cran_tarballs hashing stopped: ", conditionMessage(e))
        no_hashes("error")
      })
  } else {
    no_hashes("skipped")
  }

  # What each table and column means, from dictionary.csv. A fault in that file
  # costs the day its descriptions, not its release.
  tryCatch({
    dictionary <- read_dictionary(dictionary_csv)
    con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
    tryCatch(write_dictionary(con, dictionary),
             finally = RSQLite::dbDisconnect(con))
  }, error = function(e) {
    cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
  })

  # 6. Integrity / completeness core over the finalized DB FILE. Every
  #    connection to db_path is closed above (export_archive, each names write,
  #    the hashing and the dictionary disconnect before returning), so
  #    db_bytes/db_sha256 hash the exact published bytes.
  #
  #    complete = full-not-partial: the DB holds the full dataset the merge
  #    consumes. The archive tables are always a full stateless rebuild (a
  #    truncated fetch aborts before any write via the fetch-sanity floor), so
  #    the only conditionally-present table is cran_names_all, written only when
  #    a names write actually ran (n_names is non-NA). When the prior names
  #    table is unreachable, or a partial fetch fails the size gate with no
  #    prior to reuse, the DB is written WITHOUT that table, a partial DB the
  #    release step also declines to publish. complete is therefore DERIVED from
  #    whether the names table was written, not hardcoded. This is completeness,
  #    not freshness; freshness is tracked separately via generated_at and
  #    source.archive_fingerprint. cran_tarballs is conditional the same way.
  core <- db_integrity_core(db_path,
                            complete = !is.na(n_names) && !is.na(tarballs$n_tarballs))

  # 7. Write manifest (existing fields preserved; the integrity/completeness
  #    core is merged in as TOP-LEVEL fields via c(), not nested).
  manifest <- c(
    list(
      release             = paste0("v", format(Sys.time(), "%Y%m%d-%H%M%S", tz = "UTC")),
      generated_at        = iso(Sys.time()),
      n_archived          = nrow(archive_df),
      n_events            = nrow(events_df),
      changed             = changed,
      n_names             = n_names,
      names_gate_ok       = names_gate_ok,
      names_healthy       = names_healthy,
      n_tarballs            = tarballs$n_tarballs,
      tarball_revisions_new = tarballs$revisions_new,
      tarballs_state        = tarballs$state,
      tarballs_error        = tarballs$error,
      tarballs_hashed         = hashes$hashed,
      tarballs_to_hash        = hashes$to_hash,
      tarball_hash_mismatches = hashes$mismatches,
      tarball_hash_failures   = hashes$failures,
      tarball_hash_stop       = hashes$stop,
      source              = list(
        archive_fingerprint = archive_fingerprint
      )
    ),
    core
  )
  write_manifest(manifest_path, manifest)

  list(changed = changed, manifest = manifest)
}

# ---------------------------------------------------------------------------
# Entry point when run as a standalone script
# ---------------------------------------------------------------------------

if (sys.nframe() == 0L) {
  args       <- commandArgs(trailingOnly = TRUE)
  out_dir    <- if (length(args) >= 1L && !startsWith(args[1L], "--")) args[1L] else "out"
  force_full <- "--bootstrap" %in% args
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  run_update(default_io(), out_dir, force_full)
}
