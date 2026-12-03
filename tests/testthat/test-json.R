test_that("the example file passes the schema", {
  expect_true(eflalo_validate(eflalo_example_path()))
})

test_that("an invalid file fails the schema", {
  doc <- jsonlite::read_json(eflalo_example_path())
  doc$positions[[1]]$SI_DATE <- "2024-02-04"
  bad <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(doc, bad, auto_unbox = TRUE, digits = NA)
  expect_error(eflalo_validate(bad))
})

test_that("reading gives five tables with database column types", {
  tables <- eflalo_json_read(eflalo_example_path())
  expect_named(tables, c("vessels", "trips", "log_events", "catches", "positions"))
  expect_equal(vapply(tables, nrow, integer(1)),
               c(vessels = 2L, trips = 1L, log_events = 2L, catches = 3L, positions = 6L))
  expect_s3_class(tables$trips$FT_DDATIM, "POSIXct")
  expect_s3_class(tables$log_events$LE_CDAT, "Date")
  expect_s3_class(tables$positions$SI_DATIM, "POSIXct")
  expect_true(all(is.na(tables$vessels$VE_TON)))
  expect_equal(sum(is.na(tables$positions$FT_REF)), 2)
})

test_that("reading then writing gives back the same JSON", {
  out <- withr::local_tempfile(fileext = ".json")
  eflalo_json_write(eflalo_json_read(eflalo_example_path()), out)
  expect_equal(jsonlite::read_json(out), jsonlite::read_json(eflalo_example_path()))
  expect_true(eflalo_validate(out))
})

test_that("empty values are left out, empty catches are [], precision is kept", {
  tables <- eflalo_json_read(eflalo_example_path())
  tables$catches <- tables$catches[0, ]
  tables$positions$SI_LATI[1] <- 69.123456789
  out <- withr::local_tempfile(fileext = ".json")
  eflalo_json_write(tables, out)
  txt <- readLines(out, warn = FALSE)
  expect_false(grepl("null", txt))
  expect_true(grepl('"catches":[]', txt, fixed = TRUE))
  expect_true(grepl("69.123456789", txt, fixed = TRUE))
  expect_true(eflalo_validate(out))
})

test_that("the small-scale dummy data passes the schema and survives a round trip", {
  expect_true(eflalo_validate(eflalo_dummy_path()))
  tables <- eflalo_json_read(eflalo_dummy_path())
  expect_equal(vapply(tables, nrow, integer(1)),
               c(vessels = 12L, trips = 12L, log_events = 15L, catches = 33L, positions = 785L))
  expect_true(all(is.na(tables$log_events$LE_MSZ)))
  expect_true(all(is.na(tables$log_events$LE_RECT)))
  out <- withr::local_tempfile(fileext = ".json")
  eflalo_json_write(tables, out)
  expect_equal(jsonlite::read_json(out), jsonlite::read_json(eflalo_dummy_path()))
  expect_true(eflalo_validate(out))
})

test_that("area codes must be FAO codes", {
  doc <- jsonlite::read_json(eflalo_dummy_path())
  doc$vessels[[1]]$trips[[1]]$log_events[[1]]$LE_DIV <- "GSA1"
  bad <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(doc, bad, auto_unbox = TRUE, digits = NA)
  expect_error(eflalo_validate(bad))
})

test_that("the datasets match their JSON files", {
  expect_equal(eflalo_example, eflalo_json_read(eflalo_example_path()))
  expect_equal(eflalo_dummy, eflalo_json_read(eflalo_dummy_path()))
})
