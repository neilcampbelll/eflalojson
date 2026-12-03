eflalo_table_names <- c("vessels", "trips", "log_events", "catches", "positions")

#' Create the database tables
#'
#' Creates the five tables, if they do not already exist, with keys that make
#' the database refuse:
#' * a trip, log event or species catch that is already in the database;
#' * a position that points to a vessel, trip or log event that does not exist;
#' * a position that points to a trip of a different vessel, or a log event of
#'   a different trip.
#'
#' Positions can still be re-matched (their `FT_REF` and `LE_ID` updated) and
#' given an `SI_STATE`. DuckDB does not allow a trip or log event to be
#' deleted or have its ID changed while positions or catches still refer to it.
#'
#' This is called by [eflalo_json_to_duckdb()], so you rarely need it directly.
#'
#' @param con A DBI connection to a DuckDB database.
#' @return `con`, invisibly.
#' @export
eflalo_create_tables <- function(con) {
  ddl <- c(
    "CREATE TABLE IF NOT EXISTS vessels (
       VE_REF VARCHAR PRIMARY KEY, VE_FLT VARCHAR NOT NULL, VE_COU VARCHAR NOT NULL,
       VE_LEN DOUBLE NOT NULL, VE_KW DOUBLE NOT NULL, VE_TON DOUBLE)",
    "CREATE TABLE IF NOT EXISTS trips (
       VE_REF VARCHAR NOT NULL REFERENCES vessels (VE_REF), FT_REF VARCHAR PRIMARY KEY,
       FT_DCOU VARCHAR NOT NULL, FT_DHAR VARCHAR NOT NULL, FT_DDATIM TIMESTAMP NOT NULL,
       FT_LCOU VARCHAR NOT NULL, FT_LHAR VARCHAR NOT NULL, FT_LDATIM TIMESTAMP NOT NULL,
       UNIQUE (VE_REF, FT_REF))",
    "CREATE TABLE IF NOT EXISTS log_events (
       FT_REF VARCHAR NOT NULL REFERENCES trips (FT_REF), LE_ID VARCHAR PRIMARY KEY,
       LE_CDAT DATE NOT NULL, LE_STIME VARCHAR, LE_ETIME VARCHAR,
       LE_SLAT DOUBLE, LE_SLON DOUBLE, LE_ELAT DOUBLE, LE_ELON DOUBLE,
       LE_GEAR VARCHAR NOT NULL, LE_MSZ DOUBLE, LE_RECT VARCHAR,
       LE_DIV VARCHAR NOT NULL, LE_MET VARCHAR NOT NULL,
       UNIQUE (FT_REF, LE_ID))",
    "CREATE TABLE IF NOT EXISTS catches (
       LE_ID VARCHAR NOT NULL REFERENCES log_events (LE_ID), LE_SPP VARCHAR NOT NULL,
       LE_KG DOUBLE NOT NULL, LE_EURO DOUBLE NOT NULL,
       PRIMARY KEY (LE_ID, LE_SPP))",
    "CREATE TABLE IF NOT EXISTS positions (
       VE_REF VARCHAR NOT NULL REFERENCES vessels (VE_REF), FT_REF VARCHAR, LE_ID VARCHAR,
       SI_LATI DOUBLE NOT NULL, SI_LONG DOUBLE NOT NULL, SI_DATIM TIMESTAMP NOT NULL,
       SI_SP DOUBLE NOT NULL, SI_HE DOUBLE NOT NULL, SI_STATE VARCHAR,
       FOREIGN KEY (VE_REF, FT_REF) REFERENCES trips (VE_REF, FT_REF),
       FOREIGN KEY (FT_REF, LE_ID) REFERENCES log_events (FT_REF, LE_ID))"
  )
  for (sql in ddl) DBI::dbExecute(con, sql)
  invisible(con)
}

#' Load a JSON file into DuckDB
#'
#' Checks the file against the schema, converts it with [eflalo_json_read()],
#' creates the tables if needed and adds the records to them. Everything is
#' added in one transaction: if any record breaks a key (for example a trip
#' that is already in the database), nothing is added.
#'
#' @param json_path Path to an EFLALO + TACSAT JSON file.
#' @param con A DBI connection to a DuckDB database.
#' @param schema_path Path to the schema. Defaults to the schema installed with
#'   the package.
#' @return The number of rows added to each table, invisibly.
#' @export
#' @examples
#' if (requireNamespace("duckdb", quietly = TRUE)) {
#'   con <- DBI::dbConnect(duckdb::duckdb())
#'   eflalo_json_to_duckdb(eflalo_example_path(), con)
#'   dplyr::tbl(con, "positions")
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
eflalo_json_to_duckdb <- function(json_path, con, schema_path = eflalo_schema_path()) {
  if (!requireNamespace("duckdb", quietly = TRUE)) {
    stop("The 'duckdb' package is needed for this function. Install it with install.packages(\"duckdb\").")
  }
  eflalo_validate(json_path, schema_path)
  tables <- eflalo_json_read(json_path)
  eflalo_create_tables(con)
  DBI::dbWithTransaction(con, {
    for (name in eflalo_table_names) {   # parents before children, so the keys are satisfied
      # Each table is registered as a temporary view (no copy, and no transaction of its own,
      # unlike dplyr::rows_append(copy = TRUE)), then inserted by column name.
      view <- paste0("eflalojson_import_", name)
      duckdb::duckdb_register(con, view, tables[[name]])
      on.exit(duckdb::duckdb_unregister(con, view), add = TRUE)
      DBI::dbExecute(con, paste0("INSERT INTO ", name, " BY NAME SELECT * FROM ", view))
    }
  })
  invisible(vapply(tables, nrow, integer(1)))
}

#' Export DuckDB tables to a JSON file
#'
#' Reads the five tables with 'dbplyr', writes them with [eflalo_json_write()]
#' and checks the result against the schema.
#'
#' @param con A DBI connection to a DuckDB database containing the tables.
#' @param json_path Path of the JSON file to write.
#' @param schema_path Path to the schema. Defaults to the schema installed with
#'   the package.
#' @param ve_ref Optional vector of vessel IDs. If given, only those vessels,
#'   their trips, log events, catches and positions are exported, for example
#'   to split a large export into several files.
#' @param pretty If `TRUE`, indent the JSON for reading by eye.
#' @return `json_path`, invisibly.
#' @export
#' @examples
#' if (requireNamespace("duckdb", quietly = TRUE)) {
#'   con <- DBI::dbConnect(duckdb::duckdb())
#'   eflalo_json_to_duckdb(eflalo_example_path(), con)
#'   out <- tempfile(fileext = ".json")
#'   duckdb_to_eflalo_json(con, out, ve_ref = "NOR00042")
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
duckdb_to_eflalo_json <- function(con, json_path, schema_path = eflalo_schema_path(),
                                  ve_ref = NULL, pretty = FALSE) {
  vessels    <- tbl(con, "vessels")
  trips      <- tbl(con, "trips")
  log_events <- tbl(con, "log_events")
  catches    <- tbl(con, "catches")
  positions  <- tbl(con, "positions")

  if (!is.null(ve_ref)) {
    vessels    <- filter(vessels, VE_REF %in% !!ve_ref)
    trips      <- filter(trips, VE_REF %in% !!ve_ref)
    log_events <- semi_join(log_events, trips, by = "FT_REF")
    catches    <- semi_join(catches, log_events, by = "LE_ID")
    positions  <- filter(positions, VE_REF %in% !!ve_ref)
  }

  tables <- list(
    vessels    = collect(arrange(vessels, VE_REF)),
    trips      = collect(arrange(trips, VE_REF, FT_DDATIM)),
    log_events = collect(arrange(log_events, FT_REF, LE_ID)),
    catches    = collect(arrange(catches, LE_ID, LE_SPP)),
    positions  = collect(arrange(positions, VE_REF, SI_DATIM))
  )

  eflalo_json_write(tables, json_path, pretty = pretty)
  eflalo_validate(json_path, schema_path)
  invisible(json_path)
}
