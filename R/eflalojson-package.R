#' eflalojson: EFLALO and TACSAT data as JSON, stored in DuckDB
#'
#' A JSON exchange format for ICES EFLALO2 logbook data and TACSAT2 position
#' data, with tools to validate files and to move data between JSON and DuckDB.
#'
#' The JSON file holds:
#' * `crs`: the coordinate reference system (`"EPSG:4326"`).
#' * `vessels`: the logbook, nested as vessels, trips, log events and catches
#'   (one catch entry per FAO species code).
#' * `positions`: one flat list of TACSAT records. Each position always has
#'   `VE_REF`, and gains `FT_REF` when matched to a trip and `LE_ID` when
#'   matched to a log event. `SI_STATE` records the validated activity.
#'
#' In the database the same data is held in five tables: `vessels`, `trips`,
#' `log_events`, `catches` and `positions`.
#'
#' Main functions:
#' * [eflalo_json_to_duckdb()]: validate a JSON file and load it into DuckDB.
#' * [duckdb_to_eflalo_json()]: export DuckDB tables to a validated JSON file.
#' * [eflalo_validate()]: check a JSON file against the schema.
#' * [eflalo_json_read()] and [eflalo_json_write()]: convert between JSON and
#'   a list of tibbles, without a database.
#' * [eflalo_json_to_gpkg()] and [eflalo_gpkg_write()]: write the data to a
#'   GeoPackage for QGIS and other GIS software.
#' * [plot_trips()], [plot_fishing_raster()] and [plot_catch_by_vessel()]:
#'   example plots of data in the database.
#'
#' @keywords internal
#' @importFrom dplyr .data all_of arrange as_tibble collect count desc filter group_by
#'   inner_join mutate rows_append select semi_join summarise tbl
#' @importFrom dbplyr sql
"_PACKAGE"

utils::globalVariables(c(
  "VE_REF", "FT_REF", "LE_ID", "LE_SPP",
  "FT_DDAT", "FT_DTIME", "FT_LDAT", "FT_LTIME", "FT_DDATIM", "FT_LDATIM",
  "LE_CDAT", "SI_DATE", "SI_TIME", "SI_DATIM", "SI_LATI", "SI_LONG", "SI_STATE",
  "track", "cell_x", "cell_y", "n", "total", "species"
))
