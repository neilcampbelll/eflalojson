skip_if_not_installed("duckdb")
skip_if_not_installed("ggplot2")

dummy_db <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  eflalo_json_to_duckdb(eflalo_dummy_path(), con)
  con
}

test_that("plot_trips draws tracks and fishing positions", {
  con <- dummy_db()
  p <- plot_trips(con, coastline = FALSE)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$layers[[1]]$data), 785)                         # every position in a track
  expect_equal(nrow(p$layers[[2]]$data), 785 - 351)                   # grey dots: all but fishing
  expect_equal(nrow(p$layers[[3]]$data), 351)                         # fishing positions
  expect_equal(nrow(plot_trips(con, ft_ref = "TRIP002", coastline = FALSE)$layers[[1]]$data),
               nrow(dplyr::collect(dplyr::filter(dplyr::tbl(con, "positions"), FT_REF == "TRIP002"))))
  expect_error(plot_trips(con, ve_ref = "NOT_A_VESSEL", coastline = FALSE), "No positions")
})

test_that("plot_fishing_raster counts fishing positions per cell", {
  con <- dummy_db()
  p <- suppressMessages(plot_fishing_raster(con, coastline = FALSE))
  cells <- p$layers[[1]]$data
  expect_equal(sum(cells$n), 351)
  centred <- (cells$cell_x - 0.005) / 0.01                              # cells centred on 0.005
  expect_true(all(abs(centred - round(centred)) < 1e-6))
  expect_message(plot_fishing_raster(con, coastline = FALSE), "hard to see")
  expect_silent(plot_fishing_raster(con, bbox = c(-9.5, 42.1, -8.7, 42.7), coastline = FALSE))
})

test_that("plot_catch_by_vessel totals match the catches table", {
  con <- dummy_db()
  p <- plot_catch_by_vessel(con)
  expect_equal(sum(p$data$total), sum(eflalo_dummy$catches$LE_KG))
  expect_equal(nlevels(p$data$VE_REF), 12)
  # a species keeps its colour when only some vessels are shown
  palette <- function(p) p$scales$get_scales("fill")$palette(1)
  some <- plot_catch_by_vessel(con, ve_ref = c("VES009", "VES010"))
  expect_equal(palette(some)[c("RPG", "GBR")], palette(p)[c("RPG", "GBR")])
})
