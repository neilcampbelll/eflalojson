skip_if_not_installed("duckdb")

new_db <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}

row_counts <- function(con) {
  vapply(c("vessels", "trips", "log_events", "catches", "positions"),
         function(t) DBI::dbGetQuery(con, paste("SELECT count(*) AS n FROM", t))$n, numeric(1))
}

test_that("importing loads every table", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_example_path(), con)
  expect_equal(unname(row_counts(con)), c(2, 1, 2, 3, 6))
})

test_that("importing then exporting gives back the same JSON", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_example_path(), con)
  out <- withr::local_tempfile(fileext = ".json")
  duckdb_to_eflalo_json(con, out)
  expect_equal(jsonlite::read_json(out), jsonlite::read_json(eflalo_example_path()))
})

test_that("importing the same file twice adds nothing the second time", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_example_path(), con)
  expect_error(eflalo_json_to_duckdb(eflalo_example_path(), con))
  expect_equal(unname(row_counts(con)), c(2, 1, 2, 3, 6))
})

test_that("a position pointing to a log event that does not exist is refused", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_example_path(), con)
  bad <- dplyr::collect(dplyr::tbl(con, "positions"))[1, ]
  bad$LE_ID <- "NOR2024000123_9"
  expect_error(dplyr::rows_append(dplyr::tbl(con, "positions"), bad, copy = TRUE, in_place = TRUE))
})

test_that("exporting one vessel keeps only its data", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_example_path(), con)
  out <- withr::local_tempfile(fileext = ".json")
  duckdb_to_eflalo_json(con, out, ve_ref = "NOR00077")
  doc <- jsonlite::read_json(out)
  expect_length(doc$vessels, 1)
  expect_length(doc$positions, 1)
})

test_that("the small-scale dummy data loads and exports unchanged", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_dummy_path(), con)
  expect_equal(unname(row_counts(con)), c(12, 12, 15, 33, 785))
  out <- withr::local_tempfile(fileext = ".json")
  duckdb_to_eflalo_json(con, out)
  expect_equal(jsonlite::read_json(out), jsonlite::read_json(eflalo_dummy_path()))
})

test_that("the same species twice in one log event is refused", {
  con <- new_db()
  eflalo_json_to_duckdb(eflalo_dummy_path(), con)
  dup <- dplyr::collect(dplyr::tbl(con, "catches"))[1, ]
  expect_error(dplyr::rows_append(dplyr::tbl(con, "catches"), dup, copy = TRUE, in_place = TRUE))
})
