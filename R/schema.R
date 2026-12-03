#' Path to the JSON Schema
#'
#' The schema (JSON Schema draft 2020-12) that defines the EFLALO + TACSAT JSON
#' exchange format. It is installed with the package.
#'
#' @return The path to `eflalo_tacsat.schema.json`.
#' @export
#' @examples
#' eflalo_schema_path()
eflalo_schema_path <- function() {
  system.file("schema", "eflalo_tacsat.schema.json", package = "eflalojson", mustWork = TRUE)
}

#' Path to the example JSON file
#'
#' A small example file covering every match level: positions matched to a log
#' event, to a trip only, and to a vessel only, and a vessel with no trips.
#' See also [eflalo_dummy_path()] for a larger set of small-scale fisheries test data.
#'
#' @return The path to `eflalo_tacsat.example.json`.
#' @export
#' @examples
#' eflalo_example_path()
eflalo_example_path <- function() {
  system.file("extdata", "eflalo_tacsat.example.json", package = "eflalojson", mustWork = TRUE)
}

#' Path to the small-scale fisheries dummy data
#'
#' Dummy logbook data for 12 Spanish small-scale vessels (one trip each,
#' 15 log events, 33 catches) in the Atlantic (FAO divisions 27.8.c and
#' 27.9.a) and the Mediterranean (37.1.1 and 37.1.2). Log events have end
#' positions but no mesh size or ICES rectangle. Its 785 positions are
#' simulated; see [eflalo_dummy] for details.
#'
#' @return The path to `eflalo_dummy_ssf.json`.
#' @export
#' @examples
#' eflalo_dummy_path()
eflalo_dummy_path <- function() {
  system.file("extdata", "eflalo_dummy_ssf.json", package = "eflalojson", mustWork = TRUE)
}

#' Check a JSON file against the schema
#'
#' @param json_path Path to an EFLALO + TACSAT JSON file.
#' @param schema_path Path to the schema. Defaults to the schema installed with
#'   the package.
#' @return `TRUE`, invisibly, if the file is valid. Otherwise an error listing
#'   what is wrong.
#' @details This checks each value on its own (formats, codes, ranges, required
#'   fields). It does not check that a position's `FT_REF` and `LE_ID` refer to
#'   a trip and log event that exist; the database tables created by
#'   [eflalo_create_tables()] enforce that.
#' @export
#' @examples
#' eflalo_validate(eflalo_example_path())
eflalo_validate <- function(json_path, schema_path = eflalo_schema_path()) {
  jsonvalidate::json_validate(json_path, schema_path, engine = "ajv", error = TRUE)
  invisible(TRUE)
}
