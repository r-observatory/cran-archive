# scripts/helpers.R: pure helper functions for the cran-archive pipeline.

#' Null/NA/empty coalescing operator.
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

#' Parse the version string from a tarball path of the form
#' "<package>/<package>_<version>.tar.gz".
#' Returns NA_character_ when the pattern does not match.
#'
#' @param path    A tarball path string, e.g. "ACA/ACA_1.1.tar.gz".
#' @param package The package name used as the prefix in the path.
parse_archive_version <- function(path, package) {
  pat <- paste0("^", package, "/", package, "_(.+)\\.tar\\.gz$")
  m   <- regmatches(path, regexec(pat, path))[[1L]]
  if (length(m) < 2L) return(NA_character_)
  m[2L]
}

#' Extract the archival date from an X-CRAN-Comment string.
#'
#' CRAN records the true archival date in the comment prose, e.g.
#' "Archived on 2026-07-10 as ..." or "Removed on 2024-11-25 for ...". Returns
#' the first ISO date (YYYY-MM-DD) found, or NA_character_ when the comment is
#' absent or carries no date.
#'
#' @param comment A single X-CRAN-Comment string (or NA).
comment_archived_on <- function(comment) {
  if (is.null(comment) || length(comment) == 0L || is.na(comment) || !nzchar(comment)) {
    return(NA_character_)
  }
  m <- regmatches(comment, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", comment))
  if (length(m) == 0L || !nzchar(m[1L])) NA_character_ else m[1L]
}

#' Strip the leading "<verb> on <date>" status prefix (and its connector) from an
#' X-CRAN-Comment, leaving just the cause: "Archived on 2026-07-10 as email ..."
#' becomes "email ...". The date is surfaced separately via comment_archived_on(),
#' so it need not be repeated in the reason. Returns the trimmed comment unchanged
#' when there is no date to strip, and NA_character_ for an absent comment.
#'
#' @param comment A single X-CRAN-Comment string (or NA).
clean_comment_reason <- function(comment) {
  if (is.null(comment) || length(comment) == 0L || is.na(comment) || !nzchar(comment)) {
    return(NA_character_)
  }
  # Drop everything up to and including the first ISO date, then a leading
  # connector word ("as"/"for"/"at"). Applied twice to catch a stray connector
  # left when the first date is not the leading status date.
  after <- sub("^.*?[0-9]{4}-[0-9]{2}-[0-9]{2}", "", comment, perl = TRUE)
  if (!nzchar(trimws(after))) after <- comment
  after <- sub("^[ ,;:.-]*(?:as|for|at)\\b[[:space:]]*", "", after, perl = TRUE)
  after <- sub("^[ ,;:.-]*(?:as|for|at)\\b[[:space:]]*", "", after, perl = TRUE)
  after <- gsub("[[:space:]]+", " ", trimws(after))
  after <- sub("[ .]+$", "", after)
  if (nzchar(after)) after else trimws(comment)
}

#' Build a data.frame of currently-archived CRAN packages.
#'
#' A package is considered currently archived if it appears in archive_list but
#' is NOT present in current_pkgs. Packages that still have active CRAN
#' listings are excluded even though their old versions appear in archive.rds.
#'
#' @param archive_list  Named list of data.frames as returned by
#'   readRDS(url("https://cran.r-project.org/src/contrib/Meta/archive.rds")).
#'   Each element is a data.frame whose row names are tarball paths and which
#'   has an mtime column (POSIXct).
#' @param current_pkgs  Character vector of currently-available package names.
#' @param reasons       Named character vector mapping package name to a
#'   removal_reason string. Packages absent from the map receive NA.
#' @return data.frame(package, first_release, archived_on, last_version,
#'   removal_reason) sorted by package name, one row per archived package.
build_archive <- function(archive_list, current_pkgs, reasons = character(0)) {
  archived_pkgs <- setdiff(names(archive_list), current_pkgs)
  if (length(archived_pkgs) == 0L) {
    return(data.frame(
      package        = character(0),
      first_release  = character(0),
      archived_on    = character(0),
      last_version   = character(0),
      removal_reason = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(archived_pkgs, function(pkg) {
    df      <- archive_list[[pkg]]
    if (nrow(df) == 0L) return(NULL)
    mt      <- df$mtime
    min_idx <- which.min(mt)
    max_idx <- which.max(mt)
    first_release  <- format(as.Date(mt[min_idx]), "%Y-%m-%d")
    last_path      <- rownames(df)[max_idx]
    last_version   <- parse_archive_version(last_path, pkg)
    raw_reason     <- if (pkg %in% names(reasons)) unname(reasons[pkg]) else NA_character_
    # The max tarball mtime is only the LAST-RELEASE date, which can predate the
    # actual archival by years (a stable package archived when its maintainer's
    # email became undeliverable, say). CRAN records the true archival date in the
    # X-CRAN-Comment ("Archived on YYYY-MM-DD as ..."); prefer it, and fall back to
    # the tarball mtime only when the comment carries no date. The stored reason is
    # the cause only, with that "Archived on <date> as" prefix stripped (the date
    # is surfaced separately via archived_on).
    archived_on    <- comment_archived_on(raw_reason) %||%
                        format(as.Date(mt[max_idx]), "%Y-%m-%d")
    removal_reason <- clean_comment_reason(raw_reason)
    data.frame(
      package        = pkg,
      first_release  = first_release,
      archived_on    = archived_on,
      last_version   = last_version,
      removal_reason = removal_reason,
      stringsAsFactors = FALSE
    )
  })

  rows <- Filter(Negate(is.null), rows)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out[order(out$package), , drop = FALSE]
}

#' Build a long-form event table for archived CRAN packages.
#'
#' For each archived package, emits one "release" event per archived tarball
#' version (event_date = that tarball's mtime date, version from filename) plus
#' one "archived" event at the max-mtime date (the last archived version date).
#'
#' NOTE: full gap detection (archived, restored, re-archived cycles) is a future
#' refinement; this implementation treats each package as having one contiguous
#' archive history.
#'
#' @param archive_list  Named list of data.frames (see build_archive).
#' @param current_pkgs  Character vector of currently-available package names.
#' @return data.frame(package, event_date, event_type, version) ordered by
#'   package then event_date.
build_archive_events <- function(archive_list, current_pkgs) {
  archived_pkgs <- setdiff(names(archive_list), current_pkgs)
  if (length(archived_pkgs) == 0L) {
    return(data.frame(
      package    = character(0),
      event_date = character(0),
      event_type = character(0),
      version    = character(0),
      stringsAsFactors = FALSE
    ))
  }

  parts <- lapply(archived_pkgs, function(pkg) {
    df       <- archive_list[[pkg]]
    if (nrow(df) == 0L) return(NULL)
    paths    <- rownames(df)
    mt       <- df$mtime
    versions <- vapply(paths, parse_archive_version, character(1L), package = pkg)
    dates    <- format(as.Date(mt), "%Y-%m-%d")
    # One release event per tarball row
    release_rows <- data.frame(
      package    = pkg,
      event_date = dates,
      event_type = "release",
      version    = versions,
      stringsAsFactors = FALSE
    )
    # One archived event at the max-mtime date
    max_idx <- which.max(mt)
    archived_row <- data.frame(
      package    = pkg,
      event_date = dates[max_idx],
      event_type = "archived",
      version    = versions[max_idx],
      stringsAsFactors = FALSE
    )
    rbind(release_rows, archived_row)
  })

  parts <- Filter(Negate(is.null), parts)
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out[order(out$package, out$event_date), , drop = FALSE]
}

#' Export the assembled archive tables to a fresh SQLite database.
#'
#' Creates (or replaces) the file at path with three tables:
#'   cran_archive         -- one row per archived package (7 columns)
#'   cran_archive_events  -- one row per release/archived event (4 columns)
#'   cran_archive_history -- one row per archival episode (closed + at most one
#'                            open per package), with a partial unique index
#'                            enforcing at most one open episode per package.
#' and indexes on cran_archive_events(package) and cran_archive_history.
#'
#' @param path       File path for the output .db file.
#' @param archive_df data.frame with columns (package, first_release,
#'   archived_on, last_version, removal_reason) as returned by build_archive().
#'   source and updated_at columns are added automatically.
#' @param events_df  data.frame with columns (package, event_date, event_type,
#'   version) as returned by build_archive_events().
#' @param history_df data.frame with columns (package, episode_seq,
#'   archived_on, relisted_on, removal_reason, last_version, relist_source,
#'   archived_on_source) as returned by build_archive_history(). source and
#'   updated_at columns are added automatically.
#' @param lineage_df data.frame with columns (package, seq, event_date, action,
#'   reason) as returned by build_archive_lineage(). Written to
#'   cran_archive_lineage, with an action histogram in cran_archive_action_counts.
export_archive <- function(path, archive_df, events_df, history_df, lineage_df) {
  if (file.exists(path)) unlink(path)
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  on.exit(RSQLite::dbDisconnect(con), add = TRUE)

  RSQLite::dbExecute(con, "
    CREATE TABLE cran_archive (
      package        TEXT PRIMARY KEY,
      first_release  TEXT,
      archived_on    TEXT,
      last_version   TEXT,
      removal_reason TEXT,
      source         TEXT,
      updated_at     TEXT
    )
  ")

  RSQLite::dbExecute(con, "
    CREATE TABLE cran_archive_events (
      package    TEXT NOT NULL,
      event_date TEXT,
      event_type TEXT,
      version    TEXT
    )
  ")

  RSQLite::dbExecute(con,
    "CREATE INDEX idx_cran_archive_events_pkg ON cran_archive_events(package)")

  RSQLite::dbExecute(con, "
    CREATE TABLE cran_archive_history (
      package            TEXT NOT NULL,
      episode_seq        INTEGER NOT NULL,
      archived_on        TEXT NOT NULL,
      relisted_on        TEXT,
      removal_reason     TEXT,
      last_version       TEXT,
      relist_source      TEXT,
      archived_on_source TEXT,
      source             TEXT NOT NULL DEFAULT 'cran-archive-rds',
      updated_at         TEXT NOT NULL,
      PRIMARY KEY (package, episode_seq),
      CHECK (relisted_on IS NULL OR relisted_on >= archived_on)
    )
  ")
  RSQLite::dbExecute(con,
    "CREATE UNIQUE INDEX ux_cran_archive_history_open ON cran_archive_history(package) WHERE relisted_on IS NULL")
  RSQLite::dbExecute(con,
    "CREATE INDEX idx_cran_archive_history_pkg ON cran_archive_history(package)")
  RSQLite::dbExecute(con,
    "CREATE INDEX idx_cran_archive_history_relisted ON cran_archive_history(relisted_on) WHERE relisted_on IS NOT NULL")

  # Augment archive_df with source and updated_at before writing.
  # Use rep_len to safely handle the zero-row case.
  now      <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  write_df <- archive_df
  write_df$source     <- rep_len("cran-archive-rds", nrow(write_df))
  write_df$updated_at <- rep_len(now, nrow(write_df))
  write_df <- write_df[, c("package", "first_release", "archived_on",
                            "last_version", "removal_reason",
                            "source", "updated_at"),
                       drop = FALSE]

  RSQLite::dbWriteTable(con, "cran_archive",        write_df,  append = TRUE)
  RSQLite::dbWriteTable(con, "cran_archive_events", events_df, append = TRUE)

  hist_w <- history_df
  hist_w$source     <- rep_len("cran-archive-rds", nrow(hist_w))
  hist_w$updated_at <- rep_len(now, nrow(hist_w))
  hist_w <- hist_w[, c("package","episode_seq","archived_on","relisted_on","removal_reason",
                       "last_version","relist_source","archived_on_source","source","updated_at"),
                   drop = FALSE]
  RSQLite::dbWriteTable(con, "cran_archive_history", hist_w, append = TRUE)

  # Per-package ordered event lineage parsed from the PACKAGES.in annotations,
  # plus a histogram of how often each action occurs across all packages.
  RSQLite::dbExecute(con, "
    CREATE TABLE cran_archive_lineage (
      package    TEXT NOT NULL,
      seq        INTEGER NOT NULL,
      event_date TEXT,
      action     TEXT NOT NULL,
      reason     TEXT,
      PRIMARY KEY (package, seq)
    )
  ")
  RSQLite::dbExecute(con,
    "CREATE INDEX idx_cran_archive_lineage_pkg ON cran_archive_lineage(package)")
  RSQLite::dbExecute(con,
    "CREATE INDEX idx_cran_archive_lineage_action ON cran_archive_lineage(action)")

  RSQLite::dbExecute(con, "
    CREATE TABLE cran_archive_action_counts (
      action TEXT PRIMARY KEY,
      n      INTEGER NOT NULL
    )
  ")

  if (!is.null(lineage_df) && nrow(lineage_df) > 0L) {
    lin_w <- lineage_df[, c("package", "seq", "event_date", "action", "reason"), drop = FALSE]
    RSQLite::dbWriteTable(con, "cran_archive_lineage", lin_w, append = TRUE)

    tab <- as.data.frame(table(lineage_df$action), stringsAsFactors = FALSE)
    counts_df <- data.frame(action = tab[[1L]], n = as.integer(tab[[2L]]),
                            stringsAsFactors = FALSE)
    counts_df <- counts_df[order(counts_df$action), , drop = FALSE]
    RSQLite::dbWriteTable(con, "cran_archive_action_counts", counts_df, append = TRUE)
  }

  RSQLite::dbExecute(con, "VACUUM")
  invisible(NULL)
}

#' Write an R list as pretty-printed JSON.
#'
#' @param path File path for the output .json file.
#' @param obj  R list to serialise.
write_manifest <- function(path, obj) {
  jsonlite::write_json(obj, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(NULL)
}

#' Compute the lowercase hex SHA-256 of a file's exact on-disk bytes.
#'
#' Uses whatever the runner already provides, in preference order:
#'   1. digest  package        (declared: update.R attaches it)
#'   2. openssl package        (if installed)
#'   3. sha256sum (coreutils)  - present on the ubuntu-latest CI runner
#'   4. shasum -a 256 (BSD)    - macOS/local fallback
#' The pipeline already depends on digest, so that path is normally taken; the
#' remaining backends keep the helper usable on a runner without it.
#'
#' @param path File whose bytes are hashed.
#' @return Lowercase 64-char hex string.
file_sha256 <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(tolower(digest::digest(file = path, algo = "sha256")))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    return(tolower(as.character(openssl::sha256(con))))
  }
  sha_tool <- Sys.which("sha256sum")
  if (nzchar(sha_tool)) {
    out <- system2(sha_tool, shQuote(path), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  shasum_tool <- Sys.which("shasum")
  if (nzchar(shasum_tool)) {
    out <- system2(shasum_tool, c("-a", "256", shQuote(path)), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  stop("No SHA-256 backend found (need one of: digest, openssl, sha256sum, shasum)")
}

#' Build the integrity / completeness core describing a finalized SQLite file.
#'
#' Returns a named list of TOP-LEVEL manifest fields computed from the exact
#' on-disk bytes of `db_path`. Call this only after the file is finalized and
#' every DB connection to it is closed (tables/counts are enumerated over a
#' fresh connection that is disconnected before db_bytes/db_sha256 read the
#' raw file, so no open handle or journal skews the size/hash):
#'   * db_filename - basename of the file
#'   * db_bytes    - byte size of the file as a double. Deliberately NOT cast to
#'                   integer: R's integer type is 32-bit and overflows to NA
#'                   (serialized as the string "NA") for files >= ~2 GiB.
#'   * db_sha256   - lowercase hex sha256 of the file's exact bytes
#'   * tables      - named list mapping each user table to its row count
#'   * complete    - passed through by the caller. complete = the DB holds the
#'                   full, non-partial dataset (full-not-partial); freshness is
#'                   tracked separately via generated_at and the fingerprint.
#'                   The caller DERIVES this from real state rather than
#'                   hardcoding TRUE (see run_update()).
#' Lets a downstream merge content-verify the asset it pulls and confirm the
#' expected tables/rows are present.
#'
#' @param db_path  Path to the finalized SQLite database file.
#' @param complete Logical - see above.
#' @return Named list of top-level manifest fields.
db_integrity_core <- function(db_path, complete = TRUE) {
  stopifnot(file.exists(db_path))

  con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  tables <- tryCatch({
    tbl_names <- RSQLite::dbGetQuery(con, "
      SELECT name FROM sqlite_master
       WHERE type = 'table' AND name NOT LIKE 'sqlite_%'
       ORDER BY name")$name

    stats::setNames(
      lapply(tbl_names, function(t) {
        RSQLite::dbGetQuery(con, sprintf('SELECT count(*) AS n FROM "%s"', t))$n
      }),
      tbl_names
    )
  }, finally = RSQLite::dbDisconnect(con))

  # db_bytes/db_sha256 read the raw on-disk file only after the connection above
  # is closed, so no open handle or journal file skews the size/hash.
  list(
    db_filename = basename(db_path),
    db_bytes    = file.size(db_path),
    db_sha256   = file_sha256(db_path),
    tables      = tables,
    complete    = complete
  )
}

#' Parse CRAN's PACKAGES.in Debian-control file into a removal-reasons map.
#'
#' Reads the text of PACKAGES.in (fetched or provided as a string) and returns
#' a named character vector mapping package name -> X-CRAN-Comment value.  Only
#' packages that have an X-CRAN-Comment field are included; packages with no
#' comment are omitted.  Multi-line field values (continuation lines starting
#' with whitespace) are folded into a single space-separated string.  Robust to
#' CRLF and bare CR line endings.  X-CRAN-History fields are ignored.
#'
#' @param text  Character scalar: the full text of PACKAGES.in.
#' @return Named character vector (package -> X-CRAN-Comment).  Returns
#'   character(0) when no package has a comment.
parse_packages_in <- function(text) {
  # Normalize line endings: CRLF and bare CR -> LF
  text <- gsub("\r\n", "\n", text)
  text <- gsub("\r",   "\n", text)

  # Split into records on one or more consecutive blank lines
  records <- strsplit(text, "\n{2,}")[[1L]]

  result <- list()

  for (rec in records) {
    lines <- strsplit(rec, "\n")[[1L]]
    if (length(lines) == 0L) next

    pkg         <- NA_character_
    comment_val <- NULL
    in_comment  <- FALSE

    for (line in lines) {
      if (grepl("^Package:", line)) {
        pkg        <- trimws(sub("^Package:\\s*", "", line))
        in_comment <- FALSE
      } else if (grepl("^X-CRAN-Comment:", line)) {
        comment_val <- trimws(sub("^X-CRAN-Comment:\\s*", "", line))
        in_comment  <- TRUE
      } else if (in_comment && grepl("^[ \t]", line)) {
        # Continuation line. A line whose only content is "." is Debian control's
        # blank-line-within-a-field marker, so treat it as a paragraph break
        # rather than folding a literal dot into the text.
        cont <- trimws(line)
        if (cont != ".") {
          comment_val <- paste(comment_val, cont)
        }
      } else if (grepl("^[A-Za-z]", line)) {
        # Any new field header ends comment accumulation
        in_comment <- FALSE
      }
    }

    if (!is.na(pkg) && !is.null(comment_val)) {
      final_val <- gsub("[ \t]+", " ", trimws(comment_val))
      if (nzchar(final_val)) {
        result[[pkg]] <- final_val
      }
    }
  }

  if (length(result) == 0L) return(character(0))
  unlist(result)
}

#' Build the per-run CRAN name snapshot: every name in the archive index or the
#' live CRAN listing, with identity_state = "live" when currently available else
#' "archived". Casing is preserved verbatim from CRAN. One row per name_lower;
#' a case collision keeps the live entry.
build_names_all <- function(archive_list, current_pkgs) {
  all_names <- union(names(archive_list), current_pkgs)
  if (length(all_names) == 0L) {
    return(data.frame(name_lower = character(0), canonical_name = character(0),
                      identity_state = character(0), stringsAsFactors = FALSE))
  }
  df <- data.frame(
    name_lower     = tolower(all_names),
    canonical_name = all_names,
    identity_state = ifelse(all_names %in% current_pkgs, "live", "archived"),
    stringsAsFactors = FALSE
  )
  # A case collision (two CRAN names differing only in case) keeps the live row.
  df <- df[order(df$name_lower, df$identity_state != "live"), , drop = FALSE]
  df <- df[!duplicated(df$name_lower), , drop = FALSE]
  rownames(df) <- NULL
  df
}

#' Fold a per-run name snapshot into the prior published table, append-only.
#'
#' Prior rows are never dropped; their first_seen and canonical_name are frozen.
#' identity_state is refreshed for names still present this run; a name that
#' vanished upstream keeps its prior state. last_seen is the day of this run for
#' every name, vanished ones too. New names get first_seen = last_seen = now.
#' `prior_df` may be NULL or 0-row.
#'
#' @param prior_df   Prior published table, or NULL for a cold start.
#' @param current_df Per-run snapshot from build_names_all.
#' @param now        ISO 8601 date string for this run (e.g., "2026-07-09").
#' @return data.frame(name_lower, canonical_name, identity_state, first_seen,
#'   last_seen), one row per name in prior_df or current_df, sorted by name_lower.
merge_names_all <- function(prior_df, current_df, now) {
  cols  <- c("name_lower", "canonical_name", "identity_state", "first_seen", "last_seen")
  empty <- data.frame(name_lower = character(0), canonical_name = character(0),
                      identity_state = character(0), first_seen = character(0),
                      last_seen = character(0), stringsAsFactors = FALSE)
  if (is.null(prior_df) || nrow(prior_df) == 0L) prior_df <- empty

  cur_state <- current_df$identity_state
  names(cur_state) <- current_df$name_lower

  out_prior <- prior_df[, cols, drop = FALSE]
  present   <- out_prior$name_lower %in% current_df$name_lower
  st        <- out_prior$identity_state
  st[present] <- unname(cur_state[out_prior$name_lower[present]])
  out_prior$identity_state <- st
  out_prior$last_seen      <- rep_len(now, nrow(out_prior))

  fresh <- current_df[!(current_df$name_lower %in% prior_df$name_lower), , drop = FALSE]
  out_fresh <- if (nrow(fresh) > 0L) {
    data.frame(name_lower = fresh$name_lower, canonical_name = fresh$canonical_name,
               identity_state = fresh$identity_state, first_seen = now, last_seen = now,
               stringsAsFactors = FALSE)
  } else empty

  out <- rbind(out_prior, out_fresh)
  out <- out[order(out$name_lower), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Reject a partial or empty name fetch. Returns FALSE when the live-CRAN or
#' archive-index count is below its floor, signalling the caller to reuse the
#' prior published database rather than publish a shrunken one.
names_size_ok <- function(n_live, n_archive,
                          live_floor = CRAN_LIVE_FLOOR,
                          archive_floor = CRAN_ARCHIVE_FLOOR) {
  is.finite(n_live) && is.finite(n_archive) &&
    n_live >= live_floor && n_archive >= archive_floor
}

#' Write the cran_names_all table into an open connection.
export_names_all <- function(con, names_df) {
  RSQLite::dbExecute(con, "DROP TABLE IF EXISTS cran_names_all")
  RSQLite::dbExecute(con, "
    CREATE TABLE cran_names_all (
      name_lower     TEXT PRIMARY KEY,
      canonical_name TEXT NOT NULL,
      identity_state TEXT NOT NULL,
      first_seen     TEXT NOT NULL,
      last_seen      TEXT NOT NULL
    )")
  if (nrow(names_df) > 0L) {
    RSQLite::dbWriteTable(con, "cran_names_all",
      names_df[, c("name_lower", "canonical_name", "identity_state",
                   "first_seen", "last_seen"), drop = FALSE], append = TRUE)
  }
  invisible(NULL)
}

#' Normalise a reason fragment: drop a leading "as ", trailing punctuation and
#' collapse whitespace. Returns NA_character_ when nothing remains.
clean_history_reason <- function(x) {
  x <- trimws(x)
  # Strip the connector CRAN uses after the archival date ("as"/"for"/"at"),
  # matching clean_comment_reason so open- and closed-episode reasons read the same.
  x <- sub("^(as|for|at)[[:space:]]+", "", x)
  x <- sub("[.[:space:]]+$", "", x)
  x <- gsub("[[:space:]]+", " ", x)
  if (!nzchar(x)) NA_character_ else x
}

#' Parse a single X-CRAN-History string into closed/open archival episodes.
#' Only dated "Archived on YYYY-MM-DD" / "Unarchived on YYYY-MM-DD" markers are
#' recognised; other verbs (Orphaned/Removed) and undated events are ignored.
#' An "Archived" opens an episode; the next "Unarchived" closes it.
parse_history_episodes <- function(hist) {
  if (is.null(hist) || is.na(hist) || !nzchar(hist)) return(list())
  pat <- "(Archived|Unarchived) on ([0-9]{4}-[0-9]{2}-[0-9]{2})"
  g <- gregexpr(pat, hist, perl = TRUE)[[1L]]
  if (g[1L] == -1L) return(list())
  starts <- as.integer(g); lens <- attr(g, "match.length")
  markers <- lapply(seq_along(starts), function(i) {
    s <- starts[i]; e <- s + lens[i] - 1L
    txt  <- substr(hist, s, e)
    kind <- sub(" on .*$", "", txt)
    date <- sub("^.* on ", "", txt)
    reason_end <- if (i < length(starts)) starts[i + 1L] - 1L else nchar(hist)
    reason <- clean_history_reason(substr(hist, e + 1L, reason_end))
    list(kind = kind, date = date, reason = reason)
  })
  episodes <- list(); open <- NULL
  for (mk in markers) {
    if (mk$kind == "Archived") {
      if (!is.null(open)) episodes[[length(episodes) + 1L]] <- open
      open <- list(archived_on = mk$date, removal_reason = mk$reason,
                   relisted_on = NA_character_)
    } else if (mk$kind == "Unarchived" && !is.null(open)) {
      open$relisted_on <- mk$date
      episodes[[length(episodes) + 1L]] <- open
      open <- NULL
    }
  }
  if (!is.null(open)) episodes[[length(episodes) + 1L]] <- open
  episodes
}

#' Parse PACKAGES.in text into a named list: package -> list of episodes from its
#' X-CRAN-History field. Mirrors parse_packages_in()'s record/continuation walk.
parse_packages_history <- function(text) {
  text <- gsub("\r\n", "\n", text); text <- gsub("\r", "\n", text)
  records <- strsplit(text, "\n{2,}")[[1L]]
  result <- list()
  for (rec in records) {
    lines <- strsplit(rec, "\n")[[1L]]
    if (length(lines) == 0L) next
    pkg <- NA_character_; hist_val <- NULL; in_hist <- FALSE
    for (line in lines) {
      if (grepl("^Package:", line)) {
        pkg <- trimws(sub("^Package:\\s*", "", line)); in_hist <- FALSE
      } else if (grepl("^X-CRAN-History:", line)) {
        hist_val <- trimws(sub("^X-CRAN-History:\\s*", "", line)); in_hist <- TRUE
      } else if (in_hist && grepl("^[ \t]", line)) {
        cont <- trimws(line)
        if (cont != ".") hist_val <- paste(hist_val, cont)
      } else if (grepl("^[A-Za-z]", line)) {
        in_hist <- FALSE
      }
    }
    if (!is.na(pkg) && !is.null(hist_val) && nzchar(hist_val)) {
      eps <- parse_history_episodes(hist_val)
      if (length(eps) > 0L) result[[pkg]] <- eps
    }
  }
  result
}

#' Compose the durable episode table: closed episodes (from X-CRAN-History) plus
#' at most one open episode per package (the current archival, from archive_df).
#' Only well-formed CLOSED history episodes are kept, so the sole NULL-relisted_on
#' row per package is the open one (preserving the single-open invariant).
build_archive_history <- function(archive_df, history_map = list()) {
  empty <- data.frame(package=character(0), episode_seq=integer(0),
    archived_on=character(0), relisted_on=character(0), removal_reason=character(0),
    last_version=character(0), relist_source=character(0), archived_on_source=character(0),
    stringsAsFactors=FALSE)

  open_map <- list()
  if (nrow(archive_df) > 0L) for (i in seq_len(nrow(archive_df))) {
    if (is.na(archive_df$archived_on[i])) next
    p <- archive_df$package[i]
    open_map[[p]] <- list(archived_on = archive_df$archived_on[i], relisted_on = NA_character_,
      removal_reason = archive_df$removal_reason[i], last_version = archive_df$last_version[i],
      relist_source = NA_character_, archived_on_source = "archive-rds")
  }
  all_pkgs <- union(names(history_map), names(open_map))
  if (length(all_pkgs) == 0L) return(empty)

  rows <- list()
  for (p in all_pkgs) {
    eps <- list()
    for (e in (history_map[[p]] %||% list())) {
      if (is.na(e$relisted_on)) next                                   # keep only closed
      if (!is.na(e$archived_on) && e$relisted_on < e$archived_on) next # drop negative-duration
      eps[[length(eps) + 1L]] <- list(archived_on = e$archived_on, relisted_on = e$relisted_on,
        removal_reason = e$removal_reason, last_version = NA_character_,
        relist_source = "x-cran-history", archived_on_source = "x-cran-history")
    }
    if (!is.null(open_map[[p]])) {
      od  <- open_map[[p]]$archived_on
      eps <- Filter(function(e) is.na(e$archived_on) || e$archived_on != od, eps)
      eps[[length(eps) + 1L]] <- open_map[[p]]
    }
    if (length(eps) == 0L) next
    eps <- eps[order(vapply(eps, function(e) e$archived_on %||% "", character(1L)))]
    for (k in seq_along(eps)) {
      e <- eps[[k]]
      rows[[length(rows) + 1L]] <- data.frame(package = p, episode_seq = k,
        archived_on = e$archived_on, relisted_on = e$relisted_on %||% NA_character_,
        removal_reason = e$removal_reason %||% NA_character_,
        last_version = e$last_version %||% NA_character_,
        relist_source = e$relist_source %||% NA_character_,
        archived_on_source = e$archived_on_source %||% NA_character_,
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows) == 0L) return(empty)
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out[order(out$package, out$episode_seq), , drop = FALSE]
}

#' Canonicalise a CRAN status verb to one of the six lineage actions.
canon_action <- function(verb) {
  v <- tolower(verb)
  if (v %in% c("unarchived", "unorphaned", "restored", "reinstated")) "unarchived"
  else if (v == "archived")   "archived"
  else if (v == "orphaned")   "orphaned"
  else if (v == "removed")    "removed"
  else if (v == "renamed")    "renamed"
  else if (v == "replaced")   "replaced"
  else if (v == "deprecated") "deprecated"
  else NA_character_
}

# Status verbs that begin an event line.
.LINEAGE_VERBS <- c("Unarchived", "Unorphaned", "Archived", "Orphaned",
                    "Removed", "Renamed", "Replaced", "Restored",
                    "Reinstated", "Deprecated")

#' Cause for a lineage event line. For a dated event, the text after the first ISO
#' date with a leading "as"/"for"/"at" connector removed, or NA when there is no
#' cause (e.g. "Unarchived on 2020-02-13." has nothing after the date). For an
#' undated event, the line itself (a descriptive cause such as a version-range
#' removal), trailing period trimmed.
event_reason <- function(line, date) {
  if (is.na(date)) {
    r <- sub("[ .]+$", "", gsub("[[:space:]]+", " ", trimws(line)))
    return(if (nzchar(r)) r else NA_character_)
  }
  after <- sub("^.*?[0-9]{4}-[0-9]{2}-[0-9]{2}", "", line, perl = TRUE)
  after <- sub("^[ ,;:.-]*(?:as|for|at)\\b[[:space:]]*", "", after, perl = TRUE)
  after <- sub("^[ ,;:.-]*(?:as|for|at)\\b[[:space:]]*", "", after, perl = TRUE)
  after <- sub("[ .]+$", "", gsub("[[:space:]]+", " ", trimws(after)))
  if (nzchar(after)) after else NA_character_
}

#' Parse a DCF field value (X-CRAN-History or X-CRAN-Comment) into an ordered list
#' of events, each list(action, date, reason). read.dcf keeps each event on its own
#' line, so we split on newlines: a verb-led line (or a "Versions ... removed" line)
#' starts a new event; other lines are continuation reason for the current event;
#' "." marker lines and blanks are dropped. The date is the first ISO date on the
#' event line (NA when undated); the reason is the cause via event_reason() (NA when
#' a dated event carries no cause, e.g. an unarchival).
parse_event_lines <- function(field) {
  if (is.null(field) || length(field) == 0L || is.na(field) || !nzchar(field)) return(list())
  lines <- trimws(strsplit(field, "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(lines) & lines != "."]
  events <- list(); cur <- NULL
  for (ln in lines) {
    action <- NA_character_
    for (v in .LINEAGE_VERBS) {
      if (startsWith(ln, v)) {
        nxt <- substr(ln, nchar(v) + 1L, nchar(v) + 1L)
        if (!nzchar(nxt) || !grepl("[A-Za-z]", nxt)) { action <- canon_action(v); break }
      }
    }
    if (is.na(action) && grepl("^Versions? .*removed", ln)) action <- "removed"
    if (!is.na(action)) {
      if (!is.null(cur)) events <- c(events, list(cur))
      d <- regmatches(ln, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", ln))
      d <- if (length(d)) d[1L] else NA_character_
      cur <- list(action = action, date = d, reason = event_reason(ln, d))
    } else if (!is.null(cur)) {
      extra <- sub("[.[:space:]]+$", "", trimws(ln))
      cur$reason <- if (is.null(cur$reason) || is.na(cur$reason) || !nzchar(cur$reason)) extra
                    else paste(cur$reason, extra)
    }
  }
  if (!is.null(cur)) events <- c(events, list(cur))
  events
}

#' Build the per-package event lineage from a read.dcf() matrix of PACKAGES.in.
#' For each package: the past events from X-CRAN-History (chronological), then the
#' current open archival from X-CRAN-Comment, then a "replaced" event if a
#' Replaced_by field is present. Returns data.frame(package, seq, event_date,
#' action, reason) ordered by package then seq.
build_archive_lineage <- function(dcf) {
  empty <- data.frame(package = character(0), seq = integer(0), event_date = character(0),
                      action = character(0), reason = character(0), stringsAsFactors = FALSE)
  if (is.null(dcf) || nrow(dcf) == 0L || !"Package" %in% colnames(dcf)) return(empty)
  cols <- colnames(dcf)
  getf <- function(i, f) if (f %in% cols) dcf[i, f] else NA_character_
  frames <- vector("list", nrow(dcf))
  for (i in seq_len(nrow(dcf))) {
    # Matrix indexing carries the column name onto the scalar; drop it so it does
    # not surface as a discarded data.frame row name.
    pkg <- unname(dcf[i, "Package"])
    if (is.na(pkg) || !nzchar(pkg)) next
    ev <- c(parse_event_lines(getf(i, "X-CRAN-History")),
            parse_event_lines(getf(i, "X-CRAN-Comment")))
    rb <- getf(i, "Replaced_by")
    if (!is.na(rb) && nzchar(rb)) {
      ev <- c(ev, list(list(action = "replaced", date = NA_character_,
                            reason = paste0("replaced by ", trimws(rb)))))
    }
    if (length(ev) == 0L) next
    frames[[i]] <- data.frame(
      package    = pkg,
      seq        = seq_along(ev),
      event_date = vapply(ev, function(e) if (is.null(e$date) || is.na(e$date)) NA_character_ else e$date, character(1L)),
      action     = vapply(ev, function(e) e$action, character(1L)),
      reason     = vapply(ev, function(e) if (is.null(e$reason) || is.na(e$reason) || !nzchar(e$reason)) NA_character_ else e$reason, character(1L)),
      stringsAsFactors = FALSE)
  }
  frames <- Filter(Negate(is.null), frames)
  if (length(frames) == 0L) return(empty)
  out <- do.call(rbind, frames); rownames(out) <- NULL
  out[order(out$package, out$seq), , drop = FALSE]
}

# ---------------------------------------------------------------------------
# The live CRAN list
# ---------------------------------------------------------------------------

#' CRAN's PACKAGES index as available.packages() reads it, with only the
#' duplicates filter. The default filters would drop OS_type: windows packages
#' and any package needing a newer R than this runner, which would mark live
#' packages as archived. A Recommended package listed twice keeps one row.
cran_available <- function(repos) {
  utils::available.packages(repos = repos, type = "source", filters = "duplicates")
}

#' Package, version and MD5sum from the main-tree rows of an
#' available.packages() matrix (not the Path: <R version>/Recommended copies).
#' An empty MD5sum is NA.
packages_md5_from <- function(ap, contriburl) {
  main <- sub("/+$", "", ap[, "Repository"]) == sub("/+$", "", contriburl)
  md5  <- unname(ap[main, "MD5sum"])
  md5[!is.na(md5) & !nzchar(md5)] <- NA_character_
  data.frame(package = unname(ap[main, "Package"]),
             version = unname(ap[main, "Version"]),
             md5sum  = md5, stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# cran_tarballs: exact size, mtime and MD5 of every CRAN source tarball
# ---------------------------------------------------------------------------

TARBALL_COLS <- c("package", "version", "revision", "size_bytes", "mtime",
                  "md5sum", "listing", "first_seen", "last_seen",
                  "sha256", "hashed_at")

#' A zero-row cran_tarballs frame.
empty_tarballs <- function() {
  data.frame(package = character(0), version = character(0), revision = integer(0),
             size_bytes = integer(0), mtime = character(0), md5sum = character(0),
             listing = character(0), first_seen = character(0),
             last_seen = character(0), sha256 = character(0),
             hashed_at = character(0), stringsAsFactors = FALSE)
}

#' One row per source tarball in today's indexes: package, version, size_bytes
#' (integer bytes), mtime (UTC, whole seconds), md5sum and listing.
#'
#' archive_list is Meta/archive.rds (package -> file.info frame keyed by
#' "<pkg>/<pkg>_<ver>.tar.gz"); paths of any other shape, such as
#' "calibFit/Ancestry/calib_2.0.1.tar.gz" or "relax/Old/relax_1.00.tar.gz",
#' are skipped. current_df is Meta/current.rds (keyed "<pkg>_<ver>.tar.gz").
#' md5_df is packages_md5_from() or NULL; the MD5 goes on current files only.
#' A file in both indexes at once is kept once, as current.
build_tarball_snapshot <- function(archive_list, current_df, md5_df) {
  n     <- vapply(archive_list, NROW, integer(1))
  pkg   <- rep(names(archive_list), n)
  path  <- as.character(unlist(lapply(archive_list, rownames), use.names = FALSE))
  size  <- as.numeric(unlist(lapply(archive_list, function(d) d$size), use.names = FALSE))
  mt    <- as.numeric(unlist(lapply(archive_list, function(d) as.numeric(d$mtime)),
                             use.names = FALSE))
  prefix <- paste0(pkg, "/", pkg, "_")
  ver    <- substr(path, nchar(prefix) + 1L, nchar(path) - 7L)
  keep   <- startsWith(path, prefix) & endsWith(path, ".tar.gz") &
            nzchar(ver) & !grepl("/", ver, fixed = TRUE)

  files <- rownames(current_df) %||% character(0)
  m     <- regmatches(files, regexec("^([^_/]+)_([^_/]+)\\.tar\\.gz$", files))
  ok    <- lengths(m) == 3L

  snap <- data.frame(
    package    = c(pkg[keep], vapply(m[ok], `[`, "", 2L)),
    version    = c(ver[keep], vapply(m[ok], `[`, "", 3L)),
    size       = c(size[keep], as.numeric(current_df$size)[ok]),
    mt         = c(mt[keep], as.numeric(current_df$mtime)[ok]),
    listing    = c(rep("archive", sum(keep)), rep("current", sum(ok))),
    stringsAsFactors = FALSE)
  snap <- snap[!is.na(snap$size) & !is.na(snap$mt), , drop = FALSE]
  snap$size_bytes <- as.integer(round(snap$size))
  snap$mtime      <- format(.POSIXct(snap$mt, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # A file caught in both listings mid-move counts once, as current.
  snap <- snap[order(snap$listing != "current"), , drop = FALSE]
  dup  <- duplicated(paste(snap$package, snap$version, snap$size_bytes, snap$mtime, sep = "\t"))
  snap <- snap[!dup, , drop = FALSE]

  if (is.null(md5_df)) md5_df <- data.frame(package = character(0), version = character(0),
                                            md5sum = character(0), stringsAsFactors = FALSE)
  hit <- match(paste(snap$package, snap$version, sep = "\t"),
               paste(md5_df$package, md5_df$version, sep = "\t"))
  snap$md5sum <- as.character(ifelse(snap$listing == "current", md5_df$md5sum[hit], NA_character_))

  snap <- snap[order(snap$package, snap$version, snap$mtime),
               c("package", "version", "size_bytes", "mtime", "md5sum", "listing"), drop = FALSE]
  rownames(snap) <- NULL
  snap
}

#' Whether a snapshot is complete enough to fold in: at least min_current
#' current files and min_archive archived packages. A failed read (NULL) never is.
tarball_snapshot_healthy <- function(snapshot, min_current = CURRENT_PKGS_FLOOR,
                                     min_archive = ARCHIVE_LIST_FLOOR) {
  if (!is.data.frame(snapshot)) return(FALSE)
  n_current <- sum(snapshot$listing == "current")
  n_archive <- length(unique(snapshot$package[snapshot$listing == "archive"]))
  n_current >= min_current && n_archive >= min_archive
}

#' Fold today's snapshot into the prior cran_tarballs.
#'
#' A file is identified by (size_bytes, mtime) within its (package, version);
#' the MD5 is an attribute. A known file advances last_seen, takes today's
#' listing and, when PACKAGES gives one, today's MD5 (filling a NULL or
#' replacing a stale one), unless the file's own bytes were hashed already. Its
#' sha256 and hashed_at carry over. An unknown file opens revision max + 1,
#' numbered by mtime when several arrive at once, with no hashes yet. A file in
#' the snapshot more than once is taken once. A stored file not listed today
#' becomes 'gone' with last_seen frozen. More than storm_max new files for
#' versions already recorded returns the prior table unchanged with state
#' "storm".
#'
#' @return list(table, state = "cold_start" | "updated" | "storm", new_revisions)
merge_tarballs <- function(prior, snapshot, today, storm_max = TARBALL_REVISION_STORM_MAX) {
  if (is.null(prior)) prior <- empty_tarballs()
  prior <- prior[, TARBALL_COLS, drop = FALSE]
  prior$revision   <- as.integer(prior$revision)
  prior$size_bytes <- as.integer(prior$size_bytes)
  snapshot$size_bytes <- as.integer(snapshot$size_bytes)

  file_key <- function(d) paste(d$package, d$version, sprintf("%d", d$size_bytes), d$mtime, sep = "\t")
  pv_key   <- function(d) paste(d$package, d$version, sep = "\t")

  # One row per file, or a file listed twice would open two revisions. The
  # current row wins, then a row with an MD5.
  snapshot <- snapshot[order(snapshot$listing != "current", is.na(snapshot$md5sum)), , drop = FALSE]
  snapshot <- snapshot[!duplicated(file_key(snapshot)), , drop = FALSE]

  pk <- file_key(prior)
  sk <- file_key(snapshot)

  out  <- prior
  hit  <- match(pk, sk)
  seen <- !is.na(hit)
  out$last_seen[seen] <- today
  out$listing[seen]   <- snapshot$listing[hit[seen]]
  # A hashed file's MD5 was checked against its bytes, so PACKAGES no longer
  # changes it.
  md5  <- snapshot$md5sum[hit[seen]]
  take <- !is.na(md5) & is.na(out$sha256[seen])
  out$md5sum[seen][take] <- md5[take]
  out$listing[!seen] <- "gone"

  fresh <- snapshot[!(sk %in% pk), , drop = FALSE]
  fresh <- fresh[order(fresh$package, fresh$version, fresh$mtime), , drop = FALSE]
  fresh_pv <- pv_key(fresh)
  known    <- fresh_pv %in% pv_key(prior)
  if (sum(known) > storm_max) {
    return(list(table = prior, state = "storm", new_revisions = 0L))
  }
  top  <- if (nrow(prior) > 0L) tapply(prior$revision, pv_key(prior), max) else integer(0)
  base <- ifelse(known, top[fresh_pv], 0L)
  rank <- ave(seq_along(fresh_pv), fresh_pv, FUN = seq_along)
  added <- data.frame(
    package = fresh$package, version = fresh$version,
    revision = as.integer(base + rank), size_bytes = fresh$size_bytes,
    mtime = fresh$mtime, md5sum = as.character(fresh$md5sum), listing = fresh$listing,
    first_seen = rep(today, nrow(fresh)), last_seen = rep(today, nrow(fresh)),
    sha256 = rep(NA_character_, nrow(fresh)), hashed_at = rep(NA_character_, nrow(fresh)),
    stringsAsFactors = FALSE)

  table <- rbind(out, added)
  table <- table[order(table$package, table$version, table$revision), , drop = FALSE]
  rownames(table) <- NULL
  list(table = table,
       state = if (nrow(prior) == 0L) "cold_start" else "updated",
       new_revisions = nrow(added))
}

#' Write cran_tarballs into an open connection, replacing any earlier copy.
export_tarballs <- function(con, df) {
  DBI::dbWithTransaction(con, {
    RSQLite::dbExecute(con, "DROP TABLE IF EXISTS cran_tarballs")
    RSQLite::dbExecute(con, "
      CREATE TABLE cran_tarballs (
        package TEXT NOT NULL, version TEXT NOT NULL,
        revision INTEGER NOT NULL,   -- 1 for the first file seen, +1 per replacement
        size_bytes INTEGER NOT NULL,
        mtime TEXT NOT NULL,         -- UTC ISO-8601
        md5sum TEXT,                 -- from PACKAGES while current, else from the bytes
        listing TEXT NOT NULL,       -- 'current' | 'archive' | 'gone'
        first_seen TEXT NOT NULL, last_seen TEXT NOT NULL,
        sha256 TEXT,                 -- of the downloaded bytes, once verified
        hashed_at TEXT,              -- UTC ISO-8601
        PRIMARY KEY (package, version, revision),
        CHECK (last_seen >= first_seen)) WITHOUT ROWID")
    if (nrow(df) > 0L) {
      RSQLite::dbWriteTable(con, "cran_tarballs", df[, TARBALL_COLS, drop = FALSE], append = TRUE)
    }
  })
  invisible(nrow(df))
}

#' cran_names_all from a downloaded prior database, or zero rows when that
#' database never had the table (the genuine cold start).
read_prev_names <- function(db_path) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(RSQLite::dbDisconnect(con), add = TRUE)
  if (!RSQLite::dbExistsTable(con, "cran_names_all")) {
    return(data.frame(name_lower = character(0), canonical_name = character(0),
                      identity_state = character(0), first_seen = character(0),
                      last_seen = character(0), stringsAsFactors = FALSE))
  }
  RSQLite::dbGetQuery(con, "SELECT * FROM cran_names_all")
}

#' cran_tarballs from a downloaded prior database, or zero rows when that
#' database never had the table (the first run then numbers every file).
#' A table from before the hash columns gains them first.
#' Throws when the file cannot be read, which the caller treats as unreachable.
read_prev_tarballs <- function(db_path) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(RSQLite::dbDisconnect(con), add = TRUE)
  if (!RSQLite::dbExistsTable(con, "cran_tarballs")) return(empty_tarballs())
  add_tarball_hash_columns(con)
  out <- RSQLite::dbGetQuery(con, paste("SELECT", paste(TARBALL_COLS, collapse = ", "),
                                        "FROM cran_tarballs"))
  # A column that is NULL throughout can come back logical.
  for (col in c("md5sum", "sha256", "hashed_at")) out[[col]] <- as.character(out[[col]])
  out
}

#' Give a cran_tarballs written before the hash columns its sha256 and
#' hashed_at, by ALTER TABLE: every row stays as it is and the new columns
#' start NULL. A table that has them is left alone.
add_tarball_hash_columns <- function(con) {
  have <- RSQLite::dbGetQuery(con, "PRAGMA table_info(cran_tarballs)")$name
  added <- setdiff(c("sha256", "hashed_at"), have)
  for (col in added) {
    RSQLite::dbExecute(con, sprintf("ALTER TABLE cran_tarballs ADD COLUMN %s TEXT", col))
  }
  invisible(added)
}

# ---------------------------------------------------------------------------
# Hashing each tarball once
# ---------------------------------------------------------------------------

#' Where a file is served: src/contrib/<pkg>_<ver>.tar.gz while current,
#' src/contrib/Archive/<pkg>/<pkg>_<ver>.tar.gz once archived.
tarball_url <- function(package, version, listing, mirror = TARBALL_MIRROR_URL) {
  file <- paste0(package, "_", version, ".tar.gz")
  ifelse(listing == "current",
         paste0(mirror, "/src/contrib/", file),
         paste0(mirror, "/src/contrib/Archive/", package, "/", file))
}

#' The files still to hash, in the order a run takes them: current files, then
#' archived files of packages still on CRAN, then the rest, newest first within
#' each. A gone file is left out: its address now serves another file or none.
tarball_hash_queue <- function(df) {
  live <- unique(df$package[df$listing == "current"])
  q <- df[is.na(df$sha256) & df$listing %in% c("current", "archive"), , drop = FALSE]
  tier <- ifelse(q$listing == "current", 1L, ifelse(q$package %in% live, 2L, 3L))
  q <- q[order(tier, q$mtime, q$package, q$version, q$revision,
               decreasing = c(FALSE, TRUE, FALSE, FALSE, FALSE), method = "radix"), , drop = FALSE]
  rownames(q) <- NULL
  q
}

#' When a run stops starting downloads: max_secs after start, or job_secs after
#' the job started (job_started, epoch seconds as text) when that is sooner.
tarball_hash_deadline <- function(start = Sys.time(),
                                  job_started = Sys.getenv("JOB_STARTED_AT"),
                                  max_secs = TARBALL_HASH_MAX_SECS,
                                  job_secs = TARBALL_HASH_JOB_SECS) {
  end <- start + max_secs
  js  <- suppressWarnings(as.numeric(job_started))
  if (length(js) == 1L && is.finite(js)) {
    end <- min(end, .POSIXct(js + job_secs, tz = attr(start, "tzone")))
  }
  end
}

#' Download each url to its destfile, all at once, naming this project in the
#' User-Agent. TRUE where that file arrived; a failure is FALSE, never an error.
download_tarballs <- function(urls, destfiles, user_agent = TARBALL_HASH_USER_AGENT,
                              timeout = TARBALL_HASH_TIMEOUT) {
  op <- options(HTTPUserAgent = user_agent, timeout = timeout)
  on.exit(options(op), add = TRUE)
  st <- tryCatch(
    suppressWarnings(utils::download.file(urls, destfiles, method = "libcurl",
                                          mode = "wb", quiet = TRUE)),
    error = function(e) NULL)
  if (is.null(st)) return(rep(FALSE, length(urls)))
  codes <- attr(st, "retvals")
  if (is.null(codes)) codes <- rep(as.integer(st), length(urls))
  codes == 0L & file.exists(destfiles)
}

#' Fetch one batch, retrying what did not arrive, and hash what verifies.
#' Returns one row per file: md5 and sha256 (NA unless verified) and problem
#' (NA, "mismatch" or "failure"). Each problem is logged.
hash_tarball_batch <- function(rows, fetch, dir, attempts, deadline, clock, pause,
                               mirror, backoff = TARBALL_HASH_BACKOFF) {
  n    <- nrow(rows)
  urls <- tarball_url(rows$package, rows$version, rows$listing, mirror)
  dest <- file.path(dir, sprintf("%d.tar.gz", seq_len(n)))
  on.exit(unlink(dest), add = TRUE)

  arrived <- rep(FALSE, n)
  for (a in seq_len(attempts)) {
    need <- which(!arrived)
    if (length(need) == 0L) break
    if (a > 1L) {
      if (clock() >= deadline) break
      pause(backoff * 2^(a - 2L))
    }
    unlink(dest[need])
    ok <- tryCatch(as.logical(fetch(urls[need], dest[need])),
                   error = function(e) rep(FALSE, length(need)))
    ok <- rep_len(ok, length(need))
    arrived[need] <- !is.na(ok) & ok & file.exists(dest[need])
  }

  out <- data.frame(md5 = rep(NA_character_, n), sha256 = rep(NA_character_, n),
                    problem = rep(NA_character_, n), stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    who <- sprintf("%s %s revision %d (%s)", rows$package[i], rows$version[i],
                   as.integer(rows$revision[i]), urls[i])
    if (!arrived[i]) {
      out$problem[i] <- "failure"
      message("download failed, nothing stored: ", who)
      next
    }
    size <- file.size(dest[i])
    if (size != rows$size_bytes[i]) {
      out$problem[i] <- "mismatch"
      message(sprintf("mismatch, nothing stored: %s is %.0f bytes, %d expected",
                      who, size, as.integer(rows$size_bytes[i])))
      next
    }
    md5  <- tolower(unname(tools::md5sum(dest[i])))
    cran <- rows$md5sum[i]
    if (!is.na(cran) && nzchar(cran) && md5 != tolower(cran)) {
      out$problem[i] <- "mismatch"
      message(sprintf("mismatch, nothing stored: %s has MD5 %s, %s expected", who, md5, cran))
      next
    }
    out$md5[i]    <- md5
    out$sha256[i] <- file_sha256(dest[i])
  }
  out
}

#' Store verified hashes. The MD5 goes in only where the row had none.
store_tarball_hashes <- function(con, rows, md5, sha256, stamp) {
  DBI::dbWithTransaction(con, {
    RSQLite::dbExecute(con, "
      UPDATE cran_tarballs
         SET sha256 = ?, hashed_at = ?, md5sum = COALESCE(NULLIF(md5sum, ''), ?)
       WHERE package = ? AND version = ? AND revision = ? AND sha256 IS NULL",
      params = list(sha256, rep(stamp, length(sha256)), md5,
                    rows$package, rows$version, as.integer(rows$revision)))
  })
  invisible(length(sha256))
}

#' Download every listed cran_tarballs file that has no sha256 yet, at most
#' max_files of them, starting none after deadline, `batch` at a time, and
#' store each one's MD5 and SHA-256 in the database at db_path once its size,
#' and CRAN's MD5 where the row has one, match. Each batch is stored as it
#' finishes, so a run that stops early keeps what it hashed. A file that does
#' not verify stores nothing and waits for a later run.
#'
#' @param fetch function(urls, destfiles) returning TRUE where a file arrived.
#' @return list(hashed, to_hash, mismatches, failures, stop), where stop is
#'   "done", "count" (max_files reached), "time" (deadline reached) or "error".
hash_tarballs <- function(db_path, fetch, deadline,
                          max_files = TARBALL_HASH_MAX_FILES,
                          batch = TARBALL_HASH_CONCURRENCY,
                          attempts = TARBALL_HASH_ATTEMPTS,
                          mirror = TARBALL_MIRROR_URL,
                          clock = Sys.time, pause = Sys.sleep) {
  started <- clock()
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(RSQLite::dbDisconnect(con), add = TRUE)
  queue <- tarball_hash_queue(RSQLite::dbGetQuery(con,
    "SELECT package, version, revision, size_bytes, mtime, md5sum, listing, sha256
       FROM cran_tarballs"))
  todo <- queue[seq_len(min(nrow(queue), max_files)), , drop = FALSE]
  dir <- tempfile("tarballs-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  hashed <- 0L; mismatches <- 0L; failures <- 0L
  stopped <- if (nrow(todo) < nrow(queue)) "count" else "done"
  for (s in seq(1L, by = batch, length.out = ceiling(nrow(todo) / batch))) {
    if (clock() >= deadline) {
      stopped <- "time"
      break
    }
    rows <- todo[s:min(s + batch - 1L, nrow(todo)), , drop = FALSE]
    err <- tryCatch({
      res <- hash_tarball_batch(rows, fetch, dir, attempts, deadline, clock, pause, mirror)
      ok  <- !is.na(res$sha256)
      if (any(ok)) {
        store_tarball_hashes(con, rows[ok, , drop = FALSE], res$md5[ok], res$sha256[ok],
                             format(clock(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
      }
      hashed     <- hashed + sum(ok)
      mismatches <- mismatches + sum(res$problem %in% "mismatch")
      failures   <- failures + sum(res$problem %in% "failure")
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(err)) {
      message("cran_tarballs hashing stopped: ", err)
      stopped <- "error"
      break
    }
  }

  to_hash <- nrow(queue) - hashed
  message(sprintf(paste("cran_tarballs hashes: %d hashed this run, %d still to hash,",
                        "%d mismatches, %d failed downloads, in %.0f s (stopped: %s)"),
                  hashed, to_hash, mismatches, failures,
                  as.numeric(difftime(clock(), started, units = "secs")), stopped))
  list(hashed = hashed, to_hash = to_hash, mismatches = mismatches,
       failures = failures, stop = stopped)
}

#' Build and write cran_tarballs for one run into the database at db_path.
#'
#' States: "cold_start" and "updated" wrote the merged table; "carried" (the
#' current index failed or came back too small) and "storm" wrote the prior
#' table back unchanged; "unreachable" (the prior table could not be read)
#' wrote nothing, and that database must not be published. When building the
#' snapshot throws, the state is "carried" and the error text is logged and
#' returned as error, which is NA otherwise.
#' @return list(state, n_tarballs, revisions_new, error)
update_tarballs <- function(io, db_path, archive_list, today,
                            min_current = CURRENT_PKGS_FLOOR,
                            min_archive = ARCHIVE_LIST_FLOOR,
                            storm_max = TARBALL_REVISION_STORM_MAX) {
  prior <- tryCatch(io$prev_tarballs(), error = function(e) NULL)
  if (is.null(prior)) {
    return(list(state = "unreachable", n_tarballs = NA, revisions_new = NA,
                error = NA_character_))
  }
  snap_error <- NA_character_
  snapshot <- tryCatch(
    build_tarball_snapshot(archive_list, io$current_rds(),
                           tryCatch(io$packages_md5(), error = function(e) NULL)),
    error = function(e) {
      snap_error <<- conditionMessage(e)
      message("cran_tarballs snapshot failed: ", snap_error)
      NULL
    })
  merged <- if (tarball_snapshot_healthy(snapshot, min_current, min_archive)) {
    merge_tarballs(prior, snapshot, today, storm_max)
  } else {
    list(table = prior, state = "carried", new_revisions = 0L)
  }
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  tryCatch(export_tarballs(con, merged$table), finally = RSQLite::dbDisconnect(con))
  list(state = merged$state, n_tarballs = nrow(merged$table),
       revisions_new = as.integer(merged$new_revisions), error = snap_error)
}

#' Default IO providers: real network fetchers for production use.
#'
#' Returns a named list of zero-argument functions:
#'   archive_rds()      -- downloads and returns the CRAN archive.rds named list.
#'   current_packages() -- the live CRAN package names, from cran_available().
#'   removal_reasons()  -- fetches PACKAGES.in and returns a named character vector
#'                         mapping package name -> X-CRAN-Comment value.
#'   removal_history()  -- fetches PACKAGES.in (cached with removal_reasons() in the
#'                         same call) and returns a named list of X-CRAN-History
#'                         episodes, package -> list of episodes.
#'   packages_dcf()     -- fetches PACKAGES.in (same cache) and returns it parsed as
#'                         a read.dcf() character matrix for the event lineage.
#'   packages_md5()     -- package, version and MD5sum of the main-tree PACKAGES rows.
#'   current_rds()      -- Meta/current.rds: file.info of every current tarball.
#'   prev_names()       -- the prior published database's cran_names_all table
#'                         (0-row on a genuine cold start; throws when the prior
#'                         release is unreachable).
#'   prev_tarballs()    -- the prior database's cran_tarballs (0-row before the
#'                         first publish of it; throws when unreachable).
#'   fetch_tarballs(urls, destfiles) -- downloads tarballs from the mirror,
#'                         TRUE where a file arrived.
default_io <- function() {
  .pin  <- NULL
  .ap   <- NULL
  .prev <- NULL
  packages_in <- function() {
    if (is.null(.pin)) {
      .pin <<- paste(readLines(url(CRAN_PACKAGES_IN_URL), warn = FALSE), collapse = "\n")
    }
    .pin
  }
  # One PACKAGES read per run, shared by every reader of it.
  available <- function() {
    if (is.null(.ap)) .ap <<- cran_available(CRAN_PACKAGES_URL)
    .ap
  }
  # The prior published database, downloaded once per run for both tables. It
  # sits under the session temp directory, which R removes on exit.
  prev_db <- function() {
    if (is.null(.prev)) {
      tmp <- tempfile(); dir.create(tmp, showWarnings = FALSE)
      st <- suppressWarnings(system2("gh",
        c("release", "download", "current", "--repo", PUBLISH_REPO,
          "--pattern", DB_FILENAME, "--dir", tmp, "--clobber"),
        stdout = FALSE, stderr = FALSE))
      db <- file.path(tmp, DB_FILENAME)
      # A failed download is a transient/network problem, not evidence that no
      # table has ever been published. Throw so the caller can tell this apart
      # from a genuine cold start and avoid resetting first_seen for everyone.
      # An empty file would open as an empty database, so it fails the same way.
      if (!prior_download_ok(st, db)) {
        stop("prior release unreachable")
      }
      .prev <<- db
    }
    .prev
  }
  list(
    archive_rds      = function() readRDS(url(CRAN_ARCHIVE_URL)),
    current_packages = function() rownames(available()),
    packages_md5     = function() packages_md5_from(available(),
                                    contrib.url(CRAN_PACKAGES_URL, type = "source")),
    current_rds      = function() readRDS(url(CRAN_CURRENT_URL)),
    removal_reasons  = function() parse_packages_in(packages_in()),
    removal_history  = function() parse_packages_history(packages_in()),
    packages_dcf     = function() read.dcf(textConnection(packages_in())),
    prev_names       = function() read_prev_names(prev_db()),
    prev_tarballs    = function() read_prev_tarballs(prev_db()),
    fetch_tarballs   = download_tarballs
  )
}

#' Whether the prior database download worked: gh exited 0 and left a file
#' that is not empty.
prior_download_ok <- function(status, path) {
  identical(as.integer(status), 0L) && file.exists(path) && isTRUE(file.size(path) > 0)
}
