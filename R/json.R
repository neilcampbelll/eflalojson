# Fields as they appear in the JSON, with their R types.
json_fields <- list(
  vessel = c(VE_REF = "character", VE_FLT = "character", VE_COU = "character",
             VE_LEN = "numeric", VE_KW = "numeric", VE_TON = "numeric"),
  trip = c(FT_REF = "character",
           FT_DCOU = "character", FT_DHAR = "character", FT_DDAT = "character", FT_DTIME = "character",
           FT_LCOU = "character", FT_LHAR = "character", FT_LDAT = "character", FT_LTIME = "character"),
  log_event = c(LE_ID = "character", LE_CDAT = "character",
                LE_STIME = "character", LE_ETIME = "character",
                LE_SLAT = "numeric", LE_SLON = "numeric", LE_ELAT = "numeric", LE_ELON = "numeric",
                LE_GEAR = "character", LE_MSZ = "numeric", LE_RECT = "character",
                LE_DIV = "character", LE_MET = "character"),
  catch = c(LE_ID = "character", LE_SPP = "character", LE_KG = "numeric", LE_EURO = "numeric"),
  position = c(VE_REF = "character", FT_REF = "character", LE_ID = "character",
               SI_LATI = "numeric", SI_LONG = "numeric", SI_DATE = "character", SI_TIME = "character",
               SI_SP = "numeric", SI_HE = "numeric", SI_STATE = "character")
)

# Turn a list of JSON records into a tibble with fixed columns and types.
# A field missing from a record becomes NA.
records_to_tibble <- function(records, fields) {
  cols <- lapply(names(fields), function(f) {
    na <- vector(fields[[f]], 0)[NA_integer_]
    vapply(records, function(r) if (is.null(r[[f]])) na else r[[f]], na, USE.NAMES = FALSE)
  })
  as_tibble(stats::setNames(cols, names(fields)))
}

#' Read a JSON file into tables
#'
#' Converts an EFLALO + TACSAT JSON file into five tibbles, in the same form as
#' the database tables. The file is not validated; use [eflalo_validate()]
#' first, or [eflalo_json_to_duckdb()], which does both.
#'
#' Dates and times are combined into `POSIXct` (UTC) columns using the
#' vmstools names: `FT_DDATIM`, `FT_LDATIM` and `SI_DATIM`. `LE_CDAT` becomes a
#' `Date`. Catches become a long table with one row per species per log event.
#'
#' @param json_path Path to an EFLALO + TACSAT JSON file.
#' @return A named list of tibbles: `vessels`, `trips`, `log_events`,
#'   `catches` and `positions`.
#' @export
#' @examples
#' tables <- eflalo_json_read(eflalo_example_path())
#' tables$positions
eflalo_json_read <- function(json_path) {
  doc <- jsonlite::read_json(json_path, simplifyVector = FALSE)

  trips <- unlist(lapply(doc$vessels, function(v)
    lapply(v$trips, function(t) c(t, VE_REF = v$VE_REF))), recursive = FALSE)

  log_events <- unlist(lapply(trips, function(t)
    lapply(t$log_events, function(e) c(e, FT_REF = t$FT_REF))), recursive = FALSE)

  catches <- unlist(lapply(log_events, function(e)
    lapply(e$catches, function(c) c(c, LE_ID = e$LE_ID))), recursive = FALSE)

  as_db_tables(list(
    vessels    = records_to_tibble(doc$vessels, table_fields$vessels),
    trips      = records_to_tibble(trips, table_fields$trips),
    log_events = records_to_tibble(log_events, table_fields$log_events),
    catches    = records_to_tibble(catches, table_fields$catches),
    positions  = records_to_tibble(doc$positions, table_fields$positions)
  ))
}

# Columns of each table as written in the JSON (dates and times as text),
# including the link to the parent table.
table_fields <- list(
  vessels    = json_fields$vessel,
  trips      = c(VE_REF = "character", json_fields$trip),
  log_events = c(FT_REF = "character", json_fields$log_event),
  catches    = json_fields$catch,
  positions  = json_fields$position
)

# Tables with dates and times as text (as in the JSON or a CSV file) -> database form.
as_db_tables <- function(tables) {
  list(
    vessels = tables$vessels,

    trips = tables$trips |>
      mutate(FT_DDATIM = as.POSIXct(paste(FT_DDAT, FT_DTIME), format = "%d/%m/%Y %H:%M", tz = "UTC"),
             FT_LDATIM = as.POSIXct(paste(FT_LDAT, FT_LTIME), format = "%d/%m/%Y %H:%M", tz = "UTC"),
             .keep = "unused"),

    log_events = tables$log_events |>
      mutate(LE_CDAT = as.Date(LE_CDAT, format = "%d/%m/%Y")),

    catches = tables$catches,

    positions = tables$positions |>
      mutate(SI_DATIM = as.POSIXct(paste(SI_DATE, SI_TIME), format = "%d/%m/%Y %H:%M", tz = "UTC"),
             .keep = "unused")
  )
}

#' Write tables to a JSON file
#'
#' The reverse of [eflalo_json_read()]: builds the nested JSON from five
#' tables and writes it to a file. The file is not validated; use
#' [eflalo_validate()] afterwards, or [duckdb_to_eflalo_json()], which does
#' both.
#'
#' Missing values (`NA`) are left out of the JSON rather than written as
#' `null`, since the schema does not allow `null`. Numbers are written at full
#' precision.
#'
#' @param tables A named list of data frames, `vessels`, `trips`,
#'   `log_events`, `catches` and `positions`, in the form returned by
#'   [eflalo_json_read()].
#' @param json_path Path of the JSON file to write.
#' @param pretty If `TRUE`, indent the JSON for reading by eye. This makes the
#'   file larger.
#' @return `json_path`, invisibly.
#' @export
#' @examples
#' tables <- eflalo_json_read(eflalo_example_path())
#' out <- tempfile(fileext = ".json")
#' eflalo_json_write(tables, out)
eflalo_json_write <- function(tables, json_path, pretty = FALSE) {
  trips <- tables$trips |>
    mutate(FT_DDAT = format(FT_DDATIM, "%d/%m/%Y", tz = "UTC"),
           FT_DTIME = format(FT_DDATIM, "%H:%M", tz = "UTC"),
           FT_LDAT = format(FT_LDATIM, "%d/%m/%Y", tz = "UTC"),
           FT_LTIME = format(FT_LDATIM, "%H:%M", tz = "UTC")) |>
    select(VE_REF, all_of(names(json_fields$trip)))

  log_events <- tables$log_events |>
    mutate(LE_CDAT = format(LE_CDAT, "%d/%m/%Y")) |>
    select(FT_REF, all_of(names(json_fields$log_event)))

  positions <- tables$positions |>
    mutate(SI_DATE = format(SI_DATIM, "%d/%m/%Y", tz = "UTC"),
           SI_TIME = format(SI_DATIM, "%H:%M", tz = "UTC")) |>
    select(all_of(names(json_fields$position)))

  catches <- select(tables$catches, all_of(names(json_fields$catch)))

  # nest catches in log events, log events in trips, and trips in vessels
  # (factor levels keep every parent, even one with no children, which is written as [])
  log_events$catches <- unname(split(select(catches, -LE_ID),
                                     factor(catches$LE_ID, levels = log_events$LE_ID)))
  trips$log_events <- unname(split(select(log_events, -FT_REF),
                                   factor(log_events$FT_REF, levels = trips$FT_REF)))
  vessels <- select(tables$vessels, all_of(names(json_fields$vessel)))
  vessels$trips <- unname(split(select(trips, -VE_REF),
                                factor(trips$VE_REF, levels = vessels$VE_REF)))

  jsonlite::write_json(list(crs = "EPSG:4326", vessels = vessels, positions = positions),
                       json_path, auto_unbox = TRUE, digits = NA, pretty = pretty)
  invisible(json_path)
}
