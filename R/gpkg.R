#' Write a JSON file to a GeoPackage for GIS
#'
#' Checks an EFLALO + TACSAT JSON file against the schema, then writes it to a
#' GeoPackage that QGIS and other GIS software can open directly. See
#' [eflalo_gpkg_write()] for the layers it contains.
#'
#' @param json_path Path to an EFLALO + TACSAT JSON file.
#' @param gpkg_path Path of the GeoPackage to write (usually ending `.gpkg`).
#' @param overwrite Replace `gpkg_path` if it already exists?
#' @param schema_path Path to the schema. Defaults to the schema installed with
#'   the package.
#' @return `gpkg_path`, invisibly.
#' @export
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   out <- tempfile(fileext = ".gpkg")
#'   eflalo_json_to_gpkg(eflalo_dummy_path(), out)
#'   sf::st_layers(out)
#' }
eflalo_json_to_gpkg <- function(json_path, gpkg_path, overwrite = FALSE,
                                schema_path = eflalo_schema_path()) {
  eflalo_validate(json_path, schema_path)
  eflalo_gpkg_write(eflalo_json_read(json_path), gpkg_path, overwrite = overwrite)
}

#' Write tables to a GeoPackage for GIS
#'
#' Writes the five tables (in the form returned by [eflalo_json_read()], or
#' collected from the database) to a GeoPackage, in WGS 84 (EPSG:4326).
#'
#' Spatial layers:
#' * `positions`: one point per position, with all position fields, including
#'   `SI_LATI` and `SI_LONG` as numbers.
#' * `tracks`: one line per trip (`FT_REF`), joining its positions in time
#'   order. Positions not matched to a trip are joined into one line per
#'   vessel per day. Each line has its vessel, trip, first and last time,
#'   and its numbers of positions and fishing positions.
#' * `log_events`: one point per log event, at its end position (`LE_ELAT`,
#'   `LE_ELON`), or its start position if it has no end position, with the
#'   log event's fields, its vessel and its total landed weight and value. Log
#'   events with neither position are left out.
#'
#' Tables without geometry, for joining in GIS: `vessels`, `trips` and
#' `catches`.
#'
#' @param tables A named list of data frames: `vessels`, `trips`,
#'   `log_events`, `catches` and `positions`.
#' @param gpkg_path Path of the GeoPackage to write.
#' @param overwrite Replace `gpkg_path` if it already exists?
#' @param fishing_states Values of `SI_STATE` counted as fishing in `tracks`.
#' @return `gpkg_path`, invisibly.
#' @export
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   out <- tempfile(fileext = ".gpkg")
#'   eflalo_gpkg_write(eflalo_dummy, out)
#' }
eflalo_gpkg_write <- function(tables, gpkg_path, overwrite = FALSE,
                              fishing_states = c("fishing", "hauling")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The 'sf' package is needed to write a GeoPackage. Install it with install.packages(\"sf\").")
  }
  if (file.exists(gpkg_path) && !overwrite) {
    stop(gpkg_path, " already exists. Use overwrite = TRUE to replace it.")
  }
  # Write to a new temporary file, then copy it into place: an existing file is only replaced
  # once the new one is complete (and GDAL never reopens a path it has seen deleted).
  tmp <- tempfile(fileext = ".gpkg")
  on.exit(unlink(tmp), add = TRUE)
  write_layer <- function(x, layer) sf::st_write(x, tmp, layer = layer, quiet = TRUE)

  # positions: points
  positions <- as.data.frame(tables$positions)
  if (nrow(positions) > 0) {
    write_layer(sf::st_as_sf(positions, coords = c("SI_LONG", "SI_LATI"), crs = 4326, remove = FALSE),
                "positions")

    # tracks: one line per trip, or per vessel per day for positions not matched to a trip
    positions <- positions[order(positions$VE_REF, positions$SI_DATIM), ]
    positions$track <- ifelse(is.na(positions$FT_REF),
                              paste(positions$VE_REF, format(positions$SI_DATIM, "%Y-%m-%d", tz = "UTC")),
                              paste(positions$VE_REF, positions$FT_REF))
    tracks <- lapply(split(positions, factor(positions$track, levels = unique(positions$track))), function(p) {
      if (nrow(p) < 2) return(NULL)
      data.frame(VE_REF = p$VE_REF[1], FT_REF = p$FT_REF[1],
                 start = min(p$SI_DATIM), end = max(p$SI_DATIM),
                 n_positions = nrow(p), n_fishing = sum(p$SI_STATE %in% fishing_states),
                 geometry = sf::st_sfc(sf::st_linestring(cbind(p$SI_LONG, p$SI_LATI)), crs = 4326))
    })
    tracks <- do.call(rbind, tracks[!vapply(tracks, is.null, logical(1))])
    if (!is.null(tracks)) write_layer(sf::st_as_sf(tracks), "tracks")
  }

  # log events: points at the end (or start) position, with vessel and catch totals
  log_events <- as.data.frame(tables$log_events)
  log_events$VE_REF <- tables$trips$VE_REF[match(log_events$FT_REF, tables$trips$FT_REF)]
  catches <- as.data.frame(tables$catches)
  log_events$LE_KG_TOTAL <- unname(tapply(catches$LE_KG, catches$LE_ID, sum)[log_events$LE_ID])
  log_events$LE_EURO_TOTAL <- unname(tapply(catches$LE_EURO, catches$LE_ID, sum)[log_events$LE_ID])
  log_events$lon <- ifelse(is.na(log_events$LE_ELON), log_events$LE_SLON, log_events$LE_ELON)
  log_events$lat <- ifelse(is.na(log_events$LE_ELAT), log_events$LE_SLAT, log_events$LE_ELAT)
  located <- !is.na(log_events$lon) & !is.na(log_events$lat)
  if (any(!located)) {
    message(sum(!located), " log event(s) have no position and are left out of the log_events layer.")
  }
  if (any(located)) {
    write_layer(sf::st_as_sf(log_events[located, ], coords = c("lon", "lat"), crs = 4326), "log_events")
  }

  # tables without geometry
  write_layer(as.data.frame(tables$vessels), "vessels")
  write_layer(as.data.frame(tables$trips), "trips")
  write_layer(catches, "catches")

  if (!file.copy(tmp, gpkg_path, overwrite = TRUE)) {
    stop("Could not write ", gpkg_path, ". If it is open in QGIS or another program, close it and try again.")
  }
  invisible(gpkg_path)
}
