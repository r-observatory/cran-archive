# cran-archive

This pipeline records the packages that have been removed from CRAN (archived), with the date and CRAN's reason, and every source tarball CRAN lists, with its size and hashes. CRAN's package index does not keep removed packages, so this fills that gap from CRAN's own archive. The result is one SQLite database, `cran-archive.db` (about 60 MB, not compressed), updated daily.

A package counts as archived when it is in CRAN's archive but no longer on CRAN. For each one the database has its first release, when and why it was archived, and its last version.

## Data access

```sh
gh release download current --repo r-observatory/cran-archive --pattern cran-archive.db
```

```r
options(timeout = 600)  # R stops a download after 60 seconds otherwise
download.file(
  "https://github.com/r-observatory/cran-archive/releases/download/current/cran-archive.db",
  "cran-archive.db", mode = "wb"
)
library(DBI)
con <- dbConnect(RSQLite::SQLite(), "cran-archive.db")

# Why packages were archived this year
dbGetQuery(con, "
  SELECT removal_reason, COUNT(*) AS packages
  FROM cran_archive
  WHERE archived_on >= '2026-01-01'
  GROUP BY removal_reason
  ORDER BY packages DESC
  LIMIT 10
")

# Every time a package was archived and came back
dbGetQuery(con, "
  SELECT episode_seq, archived_on, relisted_on, removal_reason
  FROM cran_archive_history
  WHERE package = 'abn'
  ORDER BY episode_seq
")
dbDisconnect(con)
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/cran-archive/releases/download/current/cran-archive.db",
    "cran-archive.db",
)
con = sqlite3.connect("cran-archive.db")
print(con.execute(
    "SELECT package, archived_on, removal_reason FROM cran_archive"
    " ORDER BY archived_on DESC LIMIT 10"
).fetchall())
con.close()
```

For CRAN's data together with the other R Observatory sources, use [r-observatory/data](https://github.com/r-observatory/data) or the site, [observe.rstats.dev](https://observe.rstats.dev).

## Tables

- `cran_archive` - one row per currently archived package: `package`,
  `first_release`, `archived_on`, `last_version`, `removal_reason`, `source`,
  `updated_at`. Keyed by `package`.
- `cran_archive_history` - the archive/relist history: one row per
  archival episode with `archived_on`, `removal_reason`, and `relisted_on`
  (NULL while the package is currently archived), keyed by
  `(package, episode_seq)`. It includes packages that are back on CRAN.
- `cran_archive_lineage` - the full ordered event lineage parsed from the CRAN
  annotations: one row per event with `package`, `seq` (position within the
  package's timeline), `event_date` (NULL when the event is undated), `action`
  (one of `archived`, `unarchived`, `orphaned`, `removed`, `renamed`,
  `replaced`), and `reason`, keyed by `(package, seq)`.
- `cran_archive_action_counts` - a histogram of the lineage: one row per
  `action` with its total count `n` across all packages.
- `cran_archive_events` - the releases of each currently archived package, plus
  one `archived` row: `package`, `event_date`, `event_type`, `version`. No key.
- `cran_names_all` - every package name CRAN lists now or has in its archive: `name_lower`,
  `canonical_name`, `identity_state` (`live` or `archived`), `first_seen`,
  `last_seen`. Keyed by `name_lower`.
- `cran_tarballs` - one row per source tarball file: `package`, `version`, `revision`, `size_bytes`, `mtime` (UTC), `md5sum`, `listing` (`current`, `archive` or `gone`), `first_seen`, `last_seen`, `sha256` and `hashed_at` (UTC, NULL until the file is hashed), keyed by `(package, version, revision)`.
- `data_dictionary` - what each table and column means.

## What to know before you use it

- Take the archival date from `cran_archive`, `cran_archive_history` or `cran_archive_lineage`, not from `cran_archive_events`. The `archived` row there carries the date of the package's last release, which differs from the archival date for 8,065 of the 8,715 archived packages (2026-12-24).
- CRAN gives neither a reason nor a date for 587 of the 8,715. Their `removal_reason` is NULL and their `archived_on` is the date of the last release.
- `cran_archive` and `cran_archive_events` hold only packages that are off CRAN now. For one that came back, use `cran_archive_history`.
- `first_seen` and `last_seen` in `cran_tarballs` and `cran_names_all` say when this pipeline saw something, not when CRAN did. The first run recorded everything with that day's date (2026-10-01 for the tarballs). In `cran_names_all`, `last_seen` is the day of the last run in every row, also for a name CRAN no longer lists.

## Updates

A run starts every day at 05:00 UTC and replaces both files on the rolling `current` release a few minutes later; there are no dated copies. To see how fresh the data is, read `generated_at` in [manifest.json](https://github.com/r-observatory/cran-archive/releases/download/current/manifest.json), which also lists the rows per table and the size and sha256 of the database.

## Where it comes from

The pipeline reads CRAN's archive index (`src/contrib/Meta/archive.rds`), its index of current tarballs (`src/contrib/Meta/current.rds`), the list of available packages (`src/contrib/PACKAGES.rds`), all three from cran.r-project.org, and CRAN's `PACKAGES.in` annotations. The available list is read with only the duplicates filter, so a package that declares `OS_type: windows`, or that needs a newer R than the runner, still counts as available.

## Archived packages

The archived tarballs only carry their original release dates, so the mtime of a
package's last tarball is its last *release* date, which can predate the actual
archival by years (a stable package archived only when its maintainer's email
became undeliverable, say). The archival **date** and **reason** therefore come
from CRAN's `X-CRAN-Comment` annotation, e.g.

```
X-CRAN-Comment: Archived on 2026-07-10 as email to the maintainer is undeliverable.
```

`archived_on` is the date parsed from that comment (falling back to the last
tarball mtime only when the comment carries no date), and `removal_reason` is the
cause with the leading `Archived on <date> as` prefix stripped.

A package can be archived, restored, and archived again. CRAN records these
cycles in `X-CRAN-History`, which persists even after a package returns to CRAN,
so `cran_archive_history` retains each archival and re-listing (with its date and
reason) as durable history rather than only the current state.

Beyond the archive/relist cycle, CRAN's `X-CRAN-History` and `X-CRAN-Comment`
annotations describe a wider set of events: a package may be orphaned, have
individual versions removed, be renamed, or be replaced by a successor. These
are parsed into `cran_archive_lineage`, an ordered per-package timeline where
each row is one event with its date (when stated), a canonical action, and the
cleaned reason. The recognised actions are `archived`, `unarchived` (covering
unarchival, unorphaning, restoration and reinstatement), `orphaned`, `removed`,
`renamed`, and `replaced`. A `Replaced_by` annotation is folded in as a trailing
`replaced` event. `cran_archive_action_counts` is a small companion histogram of
how many events of each action occur across all packages.

## Source tarballs

`cran_tarballs` records the exact size in bytes and the modification time of every source tarball CRAN lists, from `Meta/current.rds` and `Meta/archive.rds`, with the MD5 sum from `PACKAGES.rds` while the file is current. A file is identified by its size and mtime within its package version. When CRAN replaces the file of a version already released, the new file becomes the next `revision` and the old row stays, marked `gone` once CRAN no longer lists it. A file that moves from the current listing to the archive keeps its revision and its MD5. The MD5 is filled in, or corrected, whenever `PACKAGES.rds` gives it, until the file's own bytes are hashed, so the seconds by which that index trails `current.rds` never create a revision. Copies CRAN keeps under a package's `Ancestry/` or `Old/` folder are not recorded.

`mtime` is the upload time. `first_seen` and `last_seen` only say when this pipeline saw the file, and the first run recorded every file with that day's date.

Each file is also downloaded once to record its `sha256`, and its `md5sum` where `PACKAGES.rds` never gave one. The files come from the CDN mirror `https://cloud.r-project.org`, four at a time, with up to three tries each and a growing wait between tries, under a User-Agent that names this repository. A current file is read from `src/contrib/` and an archived one from `src/contrib/Archive/<package>/`; a `gone` file is not downloaded, since its address now serves another file or none. Before anything is stored, the download must be exactly `size_bytes` long and, where the row has CRAN's MD5, must match it. A file that does not verify, or does not download, stores nothing, is named in the run log, and is tried again on a later run. `hashed_at` is when the hashes were stored. A file with a `sha256` is never downloaded again, and a re-upload of the same version is a new revision, hashed on its own.

A run hashes at most 12,000 files and starts no download after 15 minutes of hashing, or 20 minutes after the job started, whichever comes first, so the publish step always runs inside the 30-minute job timeout. Each batch is stored as it finishes, so a run that stops on its budget publishes what it hashed. Current files go first, then archived files of packages still on CRAN, newest release first, then the rest. When hashing stops on an unexpected error, the run fails after publishing.

The table carries forward from the previous release, hashes included. If that release cannot be read, or downloads as an empty file, nothing is published. If the current index fails or lists fewer than 15,000 files, or more than 500 new files appear for versions already recorded, the previous table is kept as it was, `tarballs_state` in `manifest.json` says why, and the run fails after publishing so that someone looks. When building the day's file list stops with an error, the error text is printed in the run log and stored as `tarballs_error` in `manifest.json`.

## Manifest

A `manifest.json` accompanies the database and carries a `changed` flag so
downstream consumers can skip unchanged rebuilds, plus `n_tarballs`, `tarball_revisions_new`, `tarballs_state` (`cold_start`, `updated`, `carried`, `storm`, `unreachable` or `skipped`) and `tarballs_error` (null unless building the day's file list stopped with an error). For the hashes it carries `tarballs_hashed` (this run), `tarballs_to_hash` (listed files still without a `sha256`), `tarball_hash_mismatches`, `tarball_hash_failures` and `tarball_hash_stop` (`done`, `count`, `time`, `error` or `skipped`); the counts are null when hashing was skipped.

## Running

```sh
Rscript scripts/update.R out/            # incremental (change-gated)
Rscript scripts/update.R out/ --bootstrap  # full rebuild
Rscript tests/testthat.R                 # unit tests
```

The daily run then puts the database on the `current` release, and the manifest after it. An old file is deleted only when its replacement is whole on the release, under the temporary name `incoming-<file>.part` (`scripts/publish.R`). A run that stops before it has renamed the replacement fails, and its summary gives the command that puts the file in place.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
