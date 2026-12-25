# tests/testthat/test-dictionary-published.R: dictionary.csv against the
# cran-archive.db that run_update() writes.
if (!exists("run_update", mode = "function")) {
  source(normalizePath(testthat::test_path("..", "..", "scripts", "update.R")))
}
.dictionary_csv <- normalizePath(testthat::test_path("..", "..", "dictionary.csv"),
                                 mustWork = FALSE)

# Columns without a description until their meaning is settled, and why.
.undescribed <- c(
  cran_names_all.last_seen =
    "every run dates every name, also one CRAN no longer lists, and the code's comment says otherwise"
)

# One archived package and one on CRAN, with every reader run_update() needs.
.dictionary_io <- function() {
  no_names <- data.frame(name_lower = character(0), canonical_name = character(0),
                         identity_state = character(0), first_seen = character(0),
                         last_seen = character(0), stringsAsFactors = FALSE)
  list(
    archive_rds      = function() list(Gone = data.frame(
      size = 1000, mtime = as.POSIXct("2019-03-15", tz = "UTC"),
      row.names = "Gone/Gone_1.0.tar.gz")),
    current_packages = function() "Here",
    removal_reasons  = function() c(Gone = "Archived on 2020-01-01 as checks failed."),
    packages_dcf     = function() read.dcf(textConnection(
      "Package: Gone\nX-CRAN-Comment: Archived on 2020-01-01 as checks failed.")),
    current_rds      = function() data.frame(size = 2048, mtime = as.POSIXct("2024-02-01", tz = "UTC"),
                                             row.names = "Here_0.7.tar.gz"),
    packages_md5     = function() NULL,
    prev_names       = function() no_names,
    prev_tarballs    = function() empty_tarballs())
}

.dictionary_run <- function(out, ...) {
  run_update(.dictionary_io(), out, force_full = TRUE, min_current = 1L, min_archive = 1L,
             live_floor = 1L, archive_floor = 1L, ...)
}

test_that("the run publishes a description of every table and column", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  out <- withr::local_tempdir()
  .dictionary_run(out)
  rows <- read_dictionary(.dictionary_csv)
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, "cran-archive.db"))
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(dictionary_problems(con, rows),
               paste(names(.undescribed), "has no description"))
  expect_equal(DBI::dbReadTable(con, "data_dictionary"), rows)
  m <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_equal(m$tables$data_dictionary, nrow(rows))
})

# With a dictionary of its own, so that a fault in dictionary.csv cannot fail it.
test_that("data_dictionary is in the published file, whose size and hash the manifest gives", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dictionary.csv")
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               '"cran_archive","","One row per package.","","",""'), csv)
  out <- file.path(dir, "out")
  .dictionary_run(out, dictionary_csv = csv)
  db <- file.path(out, "cran-archive.db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  got <- DBI::dbReadTable(con, "data_dictionary")
  DBI::dbDisconnect(con)
  expect_equal(got$description, "One row per package.")
  m <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_equal(m$tables$data_dictionary, 1L)
  expect_true(m$complete)
  expect_equal(m$db_sha256, file_sha256(db))
})

test_that("a dictionary that cannot be read is a warning, and the rest is published", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dictionary.csv")
  writeLines('"table_name","description"', csv)
  out <- file.path(dir, "out")
  expect_output(.dictionary_run(out, dictionary_csv = csv),
                "^::warning::data_dictionary not written: .*no column")
  m <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_null(m$tables$data_dictionary)
  expect_equal(m$tables$cran_archive, 1L)
  expect_true(m$complete)
})
