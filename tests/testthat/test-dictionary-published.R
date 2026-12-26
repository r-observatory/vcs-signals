# dictionary.csv against the vcs-signals-summary.db that publish() writes.
.dictionary_csv <- function() testthat::test_path("..", "..", "dictionary.csv")

# With a dictionary of its own, so that a fault in dictionary.csv cannot fail it.
.small_dictionary <- function(..., env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               sprintf('"repos","%s","%s","","",""', c("", "repo_id", "owner")[seq_along(c(...))], c(...))),
             path)
  path
}

# One publish of a small working database over the release directory `rel`, and what it uploaded.
.publish_with <- function(rel, dictionary_csv, n_packages = 1L) {
  con <- new_test_db()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "INSERT INTO repos VALUES ('github.com/a/ok', 'R_1', 'github', 'github.com',
    'a', 'ok', 'a/ok', 1, ?, '2026-10-01', '2026-10-01', 'active')", params = list(n_packages))
  DBI::dbExecute(con, "INSERT INTO signals_series VALUES ('github.com/a/ok', '2026-10-01', 'stars', 42)")
  io <- local_release_io(rel)
  out <- withr::local_tempdir()
  log <- utils::capture.output(
    publish(io, con, out, "current", "live", dictionary_csv = dictionary_csv,
            base_generation = local_release_generation(rel)))
  list(uploaded = io$uploaded(), log = log)
}

.published_dictionary <- function(rel) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(rel, "vcs-signals-summary.db"))
  on.exit(DBI::dbDisconnect(con))
  if (DBI::dbExistsTable(con, "data_dictionary")) DBI::dbReadTable(con, "data_dictionary")
}

test_that("the published summary describes every table and column", {
  # The publishing jobs set this: a missing description must not cost the run.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  rel <- withr::local_tempdir()
  .publish_with(rel, .dictionary_csv())
  rows <- read_dictionary(.dictionary_csv())
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(rel, "vcs-signals-summary.db"))
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(dictionary_problems(con, rows), character(0))
  expect_equal(DBI::dbReadTable(con, "data_dictionary"), rows)
})

test_that("publish() writes data_dictionary into the summary and counts it in the manifest", {
  rel <- withr::local_tempdir()
  .publish_with(rel, .small_dictionary("One row per repository.", "The repository."))
  expect_equal(.published_dictionary(rel)$description, c("One row per repository.", "The repository."))
  man <- jsonlite::read_json(file.path(rel, "manifest.json"))
  expect_equal(man$tables$data_dictionary, 2L)
})

test_that("only a changed text uploads the summary again", {
  rel <- withr::local_tempdir()
  csv <- .small_dictionary("One row per repository.")
  expect_true("vcs-signals-summary.db" %in% .publish_with(rel, csv)$uploaded)
  expect_equal(.publish_with(rel, csv)$uploaded, "manifest.json")
  expect_true("vcs-signals-summary.db" %in%
                .publish_with(rel, .small_dictionary("One row for each repository."))$uploaded)
  expect_equal(.published_dictionary(rel)$description, "One row for each repository.")
})

test_that("a changed text alone leaves the rollback copy of the summary alone", {
  rel <- withr::local_tempdir()
  gone <- file.path(rel, "no-such-file.csv")
  prev <- "vcs-signals-summary-prev.db"
  .publish_with(rel, gone)
  # The first descriptions, and other ones.
  expect_equal(.publish_with(rel, .small_dictionary("One row per repository."))$uploaded,
               c("vcs-signals-summary.db", "manifest.json"))
  expect_equal(.publish_with(rel, .small_dictionary("One row for each repository."))$uploaded,
               c("vcs-signals-summary.db", "manifest.json"))
  # With new data beside the new text, the copy is of the summary it replaces.
  text <- .small_dictionary("A row for each repository.")
  expect_true(prev %in% .publish_with(rel, text, n_packages = 2L)$uploaded)
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(rel, prev))
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT n_packages FROM repos")$n_packages, 1L)
  expect_equal(DBI::dbReadTable(con, "data_dictionary")$description, "One row for each repository.")
  # And with new data alone.
  expect_true(prev %in% .publish_with(rel, text, n_packages = 3L)$uploaded)
})

test_that("a dictionary that cannot be read is a warning, and the published rows stay", {
  rel <- withr::local_tempdir()
  warned <- "^::warning::data_dictionary not written: "

  # Nothing published yet either: the run goes out without the table.
  first <- expect_no_warning(.publish_with(rel, file.path(rel, "no-such-file.csv")))
  expect_true(any(grepl(warned, first$log)))
  expect_true("vcs-signals-summary.db" %in% first$uploaded)
  expect_null(.published_dictionary(rel))

  .publish_with(rel, .small_dictionary("One row per repository."))
  before <- .published_dictionary(rel)
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines('"table_name","description"', bad)
  again <- .publish_with(rel, bad)
  expect_true(any(grepl(paste0(warned, ".*no column"), again$log)))
  expect_equal(again$uploaded, "manifest.json")
  expect_equal(.published_dictionary(rel), before)
})

test_that("a table that cannot be written is a warning, not a lost run", {
  rel <- withr::local_tempdir()
  # Two rows with one key pass no reader; the table refuses them.
  rows <- data.frame(table_name = "repos", column_name = "", description = c("One.", "Two."),
                     unit = NA_character_, null_means = NA_character_, source = NA_character_)
  path <- file.path(rel, "summary.db")
  out <- utils::capture.output(
    export_summary_shard(path, data.frame(), data.frame(), data.frame(), dictionary = rows))
  expect_true(any(grepl("^::warning::data_dictionary not written: ", out)))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  withr::defer(DBI::dbDisconnect(con))
  expect_true(DBI::dbExistsTable(con, "repos"))
  expect_false(DBI::dbExistsTable(con, "data_dictionary"))
})

test_that("a dictionary with fewer rows is an edit, not a loss the gate refuses", {
  rel <- withr::local_tempdir()
  .publish_with(rel, .small_dictionary("One row per repository.", "The repository.", "Its owner."))
  expect_no_error(.publish_with(rel, .small_dictionary("One row per repository.")))
  expect_equal(nrow(.published_dictionary(rel)), 1L)
})

test_that("only test.yml checks dictionary.csv against the summary", {
  dir <- testthat::test_path("..", "..", ".github", "workflows")
  runs_suite <- Filter(function(f) any(grepl("Rscript tests/testthat.R", readLines(f), fixed = TRUE)),
                       list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE))
  skips <- vapply(runs_suite, function(f) {
    # The variables of the step that runs the suite, whatever else the file sets.
    lines <- readLines(f)
    at <- grep("Rscript tests/testthat.R", lines, fixed = TRUE)[1]
    step <- lines[max(grep("^ *- name:", lines[seq_len(at)])):at]
    any(grepl('^ *SKIP_DICTIONARY_TEST: "true"$', step))
  }, logical(1))
  names(skips) <- basename(runs_suite)
  expect_equal(names(skips)[!skips], "test.yml")
  expect_setequal(names(skips)[skips],
                  c("update.yml", "weekly.yml", "ai-weekly.yml", "ai-backfill.yml", "backfill.yml"))
})
