skip_if_not_installed("sf")

test_that("the dummy data is written to a GeoPackage with all layers", {
  out <- withr::local_tempfile(fileext = ".gpkg")
  eflalo_json_to_gpkg(eflalo_dummy_path(), out)
  layers <- sf::st_layers(out)
  expect_setequal(layers$name, c("positions", "tracks", "log_events", "vessels", "trips", "catches"))
  expect_equal(layers$features[match(c("positions", "tracks", "log_events", "vessels", "trips", "catches"),
                                     layers$name)],
               c(785, 14, 15, 12, 12, 33))

  le <- sf::st_read(out, "log_events", quiet = TRUE)
  expect_equal(sum(le$LE_KG_TOTAL), sum(eflalo_dummy$catches$LE_KG))
  expect_equal(sf::st_crs(le)$epsg, 4326L)

  pos <- sf::st_read(out, "positions", quiet = TRUE)
  expect_equal(as.numeric(sf::st_coordinates(pos)[, "X"]), pos$SI_LONG)
})

test_that("an existing GeoPackage is only replaced with overwrite = TRUE", {
  out <- withr::local_tempfile(fileext = ".gpkg")
  eflalo_gpkg_write(eflalo_dummy, out)
  expect_error(eflalo_gpkg_write(eflalo_dummy, out), "already exists")
  expect_no_warning(eflalo_gpkg_write(eflalo_example, out, overwrite = TRUE))
  expect_equal(nrow(sf::st_read(out, "positions", quiet = TRUE)), 6)
})

test_that("log events without positions are left out with a message", {
  out <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(eflalo_gpkg_write(eflalo_example, out), "2 log event")
  expect_false("log_events" %in% sf::st_layers(out)$name)
})
