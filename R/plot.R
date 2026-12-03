# Example plots of data in the database.
#
# Each function queries the DuckDB tables with dplyr/dbplyr (filtering and, for the raster,
# aggregating inside the database), collects only what it needs and returns a ggplot object,
# which can be changed further with the usual ggplot2 functions.

# Colours (reference data-visualisation palette) ---------------------------------------------

plot_colours <- list(
  ink = "#191919", ink_secondary = "#666666", grid = "#e7e7e7", axis = "#c2c2c2",
  land = "#efefef", land_border = "#c2c2c2",
  track = "#b3b3b3", fishing = "#257de0",
  sequential = c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e"),
  categorical = c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2"),
  other = "#b3b3b3"
)

check_plot_packages <- function(coastline) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The 'ggplot2' package is needed for plots. Install it with install.packages(\"ggplot2\").")
  }
  if (coastline && !all(vapply(c("sf", "rnaturalearth", "rnaturalearthdata"), requireNamespace,
                               logical(1), quietly = TRUE))) {
    warning("Coastline needs the 'sf', 'rnaturalearth' and 'rnaturalearthdata' packages; ",
            "drawing the map without it.", call. = FALSE)
    return(FALSE)
  }
  coastline
}

plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = plot_colours$ink),
      axis.text = ggplot2::element_text(colour = plot_colours$ink_secondary),
      axis.title = ggplot2::element_text(colour = plot_colours$ink_secondary),
      plot.subtitle = ggplot2::element_text(colour = plot_colours$ink_secondary),
      legend.text = ggplot2::element_text(colour = plot_colours$ink_secondary),
      legend.title = ggplot2::element_text(colour = plot_colours$ink_secondary),
      panel.grid.major = ggplot2::element_line(colour = plot_colours$grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top", legend.justification = "left"
    )
}

# Natural Earth scale: "large" (1:10m) if rnaturalearthhires is installed, otherwise "medium".
coastline_scale_default <- function() {
  if (requireNamespace("rnaturalearthhires", quietly = TRUE)) "large" else "medium"
}

# Coastline layer and coordinate limits for a map of points spanning x and y.
map_frame <- function(x, y, coastline, scale, pad = 0.05) {
  if (is.null(scale)) scale <- coastline_scale_default()
  dx <- max(diff(range(x)), 0.05)
  dy <- max(diff(range(y)), 0.05)
  xlim <- range(x) + c(-1, 1) * dx * pad
  ylim <- range(y) + c(-1, 1) * dy * pad
  if (coastline) {
    land <- rnaturalearth::ne_countries(scale = scale, returnclass = "sf")
    list(ggplot2::geom_sf(data = land, fill = plot_colours$land, colour = plot_colours$land_border,
                          linewidth = 0.2, inherit.aes = FALSE),
         ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = FALSE, crs = 4326, default_crs = 4326))
  } else {
    list(ggplot2::coord_quickmap(xlim = xlim, ylim = ylim, expand = FALSE))
  }
}

filter_vessels_trips <- function(positions, ve_ref, ft_ref) {
  if (!is.null(ve_ref)) positions <- filter(positions, VE_REF %in% !!ve_ref)
  if (!is.null(ft_ref)) positions <- filter(positions, FT_REF %in% !!ft_ref)
  positions
}

#' Map vessel tracks, with fishing highlighted
#'
#' Draws each vessel's positions as a track: a grey line with a small grey dot
#' at every position, and positions whose `SI_STATE` counts as fishing drawn
#' on top in a strong colour. Positions not yet validated (no `SI_STATE`)
#' appear as grey track positions. Positions are
#' joined into one track per trip; positions not matched to a trip are joined
#' into one track per vessel per day.
#'
#' @param con A DBI connection to a DuckDB database holding the eflalojson
#'   tables (see [eflalo_json_to_duckdb()]).
#' @param ve_ref,ft_ref Optional vectors of vessel IDs and trip IDs to map.
#' @param fishing_states Values of `SI_STATE` drawn as fishing.
#' @param coastline Draw the coastline from Natural Earth? Needs the 'sf',
#'   'rnaturalearth' and 'rnaturalearthdata' packages.
#' @param coastline_scale Natural Earth scale: `"large"` (1:10m), `"medium"`
#'   (1:50m) or `"small"` (1:110m). By default `"large"` if the
#'   'rnaturalearthhires' package is installed, otherwise `"medium"`. For
#'   small-scale fisheries close to the coast `"large"` is much better; install
#'   it with `install.packages("rnaturalearthhires", repos =
#'   "https://ropensci.r-universe.dev")`.
#' @return A ggplot object.
#' @export
#' @examples
#' if (requireNamespace("duckdb", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   con <- DBI::dbConnect(duckdb::duckdb())
#'   eflalo_json_to_duckdb(eflalo_dummy_path(), con)
#'   plot_trips(con, coastline = FALSE)
#'   plot_trips(con, ft_ref = "TRIP002", coastline = FALSE)
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
plot_trips <- function(con, ve_ref = NULL, ft_ref = NULL, fishing_states = c("fishing", "hauling"),
                       coastline = TRUE, coastline_scale = NULL) {
  coastline <- check_plot_packages(coastline)

  pos <- tbl(con, "positions") |>
    filter_vessels_trips(ve_ref, ft_ref) |>
    select(VE_REF, FT_REF, SI_LATI, SI_LONG, SI_DATIM, SI_STATE) |>
    arrange(VE_REF, SI_DATIM) |>
    collect()
  if (nrow(pos) == 0) stop("No positions to plot.")

  pos$track <- ifelse(is.na(pos$FT_REF),
                      paste(pos$VE_REF, format(pos$SI_DATIM, "%Y-%m-%d")),
                      paste(pos$VE_REF, pos$FT_REF))
  is_fishing <- pos$SI_STATE %in% fishing_states
  fishing <- pos[is_fishing, ]
  other <- pos[!is_fishing, ]

  ggplot2::ggplot() +
    map_frame(pos$SI_LONG, pos$SI_LATI, coastline, coastline_scale) +
    ggplot2::geom_path(data = pos, ggplot2::aes(SI_LONG, SI_LATI, group = track, colour = "Track"),
                       linewidth = 0.3) +
    ggplot2::geom_point(data = other, ggplot2::aes(SI_LONG, SI_LATI, colour = "Track"),
                        size = 0.4) +
    ggplot2::geom_point(data = fishing, ggplot2::aes(SI_LONG, SI_LATI, colour = "Fishing"),
                        size = 0.9) +
    ggplot2::scale_colour_manual(
      NULL, values = c(Track = plot_colours$track, Fishing = plot_colours$fishing),
      breaks = c("Fishing", "Track"),
      guide = ggplot2::guide_legend(override.aes = list(linetype = c(0, 1), shape = c(16, 16),
                                                        size = c(2, 0.8)))) +
    ggplot2::labs(x = NULL, y = NULL,
                  title = "Vessel tracks",
                  subtitle = paste0(length(unique(pos$track)), " tracks, ", nrow(pos),
                                    " positions, of which ", nrow(fishing), " fishing")) +
    plot_theme()
}

#' Map fishing positions on a grid
#'
#' Counts the positions whose `SI_STATE` counts as fishing in grid cells of
#' `cell_size` degrees. The counting is done inside the database, so only one
#' row per cell is brought into R. With positions at a regular interval, the
#' count is proportional to fishing time.
#'
#' @inheritParams plot_trips
#' @param ve_ref Optional vector of vessel IDs to include.
#' @param cell_size Grid cell size in decimal degrees.
#' @param bbox Optional area to map: `c(xmin, ymin, xmax, ymax)` in decimal
#'   degrees. Cells of 0.01 degrees are about 1 km, so they are only visible
#'   when the map covers a small area.
#' @return A ggplot object.
#' @export
#' @examples
#' if (requireNamespace("duckdb", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   con <- DBI::dbConnect(duckdb::duckdb())
#'   eflalo_json_to_duckdb(eflalo_dummy_path(), con)
#'   # Rias Baixas, Galicia
#'   plot_fishing_raster(con, bbox = c(-9.5, 42.1, -8.7, 42.7), coastline = FALSE)
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
plot_fishing_raster <- function(con, cell_size = 0.01, ve_ref = NULL, bbox = NULL,
                                fishing_states = c("fishing", "hauling"),
                                coastline = TRUE, coastline_scale = NULL) {
  coastline <- check_plot_packages(coastline)

  pos <- tbl(con, "positions") |>
    filter_vessels_trips(ve_ref, NULL) |>
    filter(SI_STATE %in% !!fishing_states)
  if (!is.null(bbox)) {
    pos <- filter(pos, SI_LONG >= !!bbox[1], SI_LATI >= !!bbox[2],
                  SI_LONG <= !!bbox[3], SI_LATI <= !!bbox[4])
  }
  cells <- pos |>
    mutate(cell_x = floor(SI_LONG / !!cell_size) * !!cell_size + !!cell_size / 2,
           cell_y = floor(SI_LATI / !!cell_size) * !!cell_size + !!cell_size / 2) |>
    count(cell_x, cell_y) |>
    collect()
  if (nrow(cells) == 0) stop("No fishing positions to plot.")
  span <- max(diff(range(cells$cell_x)), diff(range(cells$cell_y)))
  if (is.null(bbox) && span > 100 * cell_size) {
    message("Fishing positions span about ", round(span, 1), " degrees, so cells of ", cell_size,
            " degrees will be hard to see. Use `bbox` to map a smaller area, or a larger `cell_size`.")
  }

  x <- if (is.null(bbox)) c(cells$cell_x - cell_size, cells$cell_x + cell_size) else bbox[c(1, 3)]
  y <- if (is.null(bbox)) c(cells$cell_y - cell_size, cells$cell_y + cell_size) else bbox[c(2, 4)]

  ggplot2::ggplot() +
    map_frame(x, y, coastline, coastline_scale, pad = if (is.null(bbox)) 0.05 else 0) +
    ggplot2::geom_tile(data = cells, ggplot2::aes(cell_x, cell_y, fill = n),
                       width = cell_size, height = cell_size) +
    ggplot2::scale_fill_gradientn("Fishing positions per cell", colours = plot_colours$sequential,
                                  limits = c(0, NA),
                                  breaks = function(l) { b <- pretty(l); b[b == round(b)] },
                                  guide = ggplot2::guide_colourbar(title.position = "top",
                                                                   barwidth = 12, barheight = 0.6)) +
    ggplot2::labs(x = NULL, y = NULL,
                  title = "Fishing activity",
                  subtitle = paste0(sum(cells$n), " fishing positions in ", nrow(cells), " cells of ",
                                    cell_size, " degrees")) +
    plot_theme()
}

#' Landings by species and vessel
#'
#' Totals landings per vessel and species inside the database (joining
#' catches to log events and trips), then draws one bar per vessel, split by
#' species. The species with the largest totals across the whole database get
#' their own colour, so a species keeps its colour when you select vessels
#' with `ve_ref`; the rest are grouped as "Other".
#'
#' @inheritParams plot_trips
#' @param ve_ref Optional vector of vessel IDs to show.
#' @param value `"kg"` for landed weight (`LE_KG`) or `"euro"` for value
#'   (`LE_EURO`).
#' @param n_species Number of species shown separately (at most 7).
#' @return A ggplot object. Its data (`p$data`) is the table of totals shown.
#' @export
#' @examples
#' if (requireNamespace("duckdb", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   con <- DBI::dbConnect(duckdb::duckdb())
#'   eflalo_json_to_duckdb(eflalo_dummy_path(), con)
#'   plot_catch_by_vessel(con)
#'   plot_catch_by_vessel(con, value = "euro")
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
plot_catch_by_vessel <- function(con, value = c("kg", "euro"), n_species = 7, ve_ref = NULL) {
  value <- match.arg(value)
  check_plot_packages(FALSE)
  n_species <- min(n_species, length(plot_colours$categorical))
  column <- if (value == "kg") "LE_KG" else "LE_EURO"

  all_totals <- tbl(con, "catches") |>
    inner_join(select(tbl(con, "log_events"), LE_ID, FT_REF), by = "LE_ID") |>
    inner_join(select(tbl(con, "trips"), FT_REF, VE_REF), by = "FT_REF") |>
    group_by(VE_REF, LE_SPP) |>
    summarise(total = sum(.data[[column]], na.rm = TRUE), .groups = "drop")

  # species ranked over all vessels, so colours do not change when vessels are selected
  by_species <- all_totals |>
    group_by(LE_SPP) |>
    summarise(total = sum(total, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(total)) |>
    collect()
  keep <- utils::head(by_species$LE_SPP, n_species)

  if (!is.null(ve_ref)) all_totals <- filter(all_totals, VE_REF %in% !!ve_ref)
  totals <- collect(all_totals)
  if (nrow(totals) == 0) stop("No catches to plot.")
  n_species_shown <- length(unique(totals$LE_SPP))
  totals$species <- ifelse(totals$LE_SPP %in% keep, totals$LE_SPP, "Other")
  totals <- stats::aggregate(total ~ VE_REF + species, data = totals, FUN = sum)
  levels_sp <- c(keep, if (any(totals$species == "Other")) "Other")
  totals$species <- factor(totals$species, levels = rev(levels_sp))
  by_vessel <- tapply(totals$total, totals$VE_REF, sum)
  totals$VE_REF <- factor(totals$VE_REF, levels = names(sort(by_vessel)))

  colours <- c(stats::setNames(plot_colours$categorical[seq_along(keep)], keep),
               Other = plot_colours$other)
  unit <- if (value == "kg") "Landings (kg)" else "Landings (EUR)"

  ggplot2::ggplot(totals, ggplot2::aes(total, VE_REF, fill = species)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.4, width = 0.7) +
    ggplot2::scale_fill_manual(NULL, values = colours, breaks = levels_sp) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(x = unit, y = NULL, title = "Landings by species and vessel",
                  subtitle = paste0(length(by_vessel), " vessels, ", n_species_shown,
                                    " species; the ", length(keep), " largest overall shown separately")) +
    plot_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
