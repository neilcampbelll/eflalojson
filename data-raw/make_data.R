# Builds the package datasets and example JSON files from the CSV files in data-raw.
#
#   data-raw/eflalo_example/*.csv  ->  data/eflalo_example.rda  +  inst/extdata/eflalo_tacsat.example.json
#   data-raw/eflalo_dummy/*.csv    ->  data/eflalo_dummy.rda    +  inst/extdata/eflalo_dummy_ssf.json
#
# The CSV files hold one table each (vessel, trip, log_event, catch, position), with dates as
# DD/MM/YYYY and times as HH:MM, as in the JSON. A missing column is filled with NA; a missing
# file gives an empty table.
#
# Run from the package folder after changing any of the CSV files:
#   source("data-raw/make_data.R")

pkgload::load_all(".")
library(dplyr)

read_table_csv <- function(path, fields) {
  raw <- if (file.exists(path)) {
    utils::read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE)
  } else {
    data.frame()
  }
  cols <- lapply(names(fields), function(f) {
    x <- if (f %in% names(raw)) raw[[f]] else rep(NA_character_, nrow(raw))
    if (fields[[f]] == "numeric") as.numeric(x) else x
  })
  as_tibble(stats::setNames(cols, names(fields)))
}

read_tables_csv <- function(dir, prefix) {
  files <- c(vessels = "vessel", trips = "trip", log_events = "log_event",
             catches = "catch", positions = "position")
  stats::setNames(lapply(names(files), function(t)
    read_table_csv(file.path(dir, paste0(prefix, "_", files[[t]], ".csv")), table_fields[[t]])),
    names(files))
}

# Put rows in the order they take in the nested JSON, so that reading the JSON back gives
# identical tables.
order_tables <- function(tables) {
  v <- arrange(tables$vessels, VE_REF)
  t <- arrange(tables$trips, match(VE_REF, v$VE_REF), FT_DDATIM, FT_REF)
  l <- arrange(tables$log_events, match(FT_REF, t$FT_REF), LE_ID)
  c <- arrange(tables$catches, match(LE_ID, l$LE_ID), LE_SPP)   # species alphabetical, as on export
  p <- arrange(tables$positions, match(VE_REF, v$VE_REF), SI_DATIM)
  list(vessels = v, trips = t, log_events = l, catches = c, positions = p)
}

build <- function(tables, name, json_file) {
  tables <- order_tables(as_db_tables(tables))
  assign(name, tables)
  save(list = name, file = file.path("data", paste0(name, ".rda")), compress = "xz", version = 2)
  eflalo_json_write(tables, file.path("inst", "extdata", json_file), pretty = TRUE)
  eflalo_validate(file.path("inst", "extdata", json_file))
  invisible(tables)
}

# Small example --------------------------------------------------------------------------

build(read_tables_csv("data-raw/eflalo_example", "eflalo_example"),
      "eflalo_example", "eflalo_tacsat.example.json")

# Small-scale fisheries dummy data -------------------------------------------------------
# Jose's original CSV files, unchanged. His area codes (GFCM GSAs and ICES 27.9.a north/south)
# are converted to FAO fishing area codes here.

fao_area <- c("27.8.c" = "27.8.c", "27.9.a_N" = "27.9.a", "27.9.a_S" = "27.9.a",
              "GSA1" = "37.1.1", "GSA3" = "37.1.1", "GSA6" = "37.1.1", "GSA7" = "37.1.2")

dummy <- read_tables_csv("data-raw/eflalo_dummy", "eflalo3_dummy")
stopifnot(all(dummy$log_events$LE_DIV %in% names(fao_area)))
dummy$log_events$LE_DIV <- unname(fao_area[dummy$log_events$LE_DIV])

build(dummy, "eflalo_dummy", "eflalo_dummy_ssf.json")
