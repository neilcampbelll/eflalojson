# eflalojson

Work with logbook data and position data as JSON, and store it in **DuckDB** for work in R with dplyr and dbplyr.

- **JSON** is seen as an exchange format. Each file is checked against a JSON Schema when it is loaded and when it is written.
- **DuckDB** stores the data. Keys in the tables stop positions from pointing to trips or log events that do not exist.
- **R** (dplyr / dbplyr) is where the data is cleaned, matched and validated.

## Installation

```r
# install.packages("remotes")
remotes::install_github("neilcampbelll/eflalojson")  
install.packages("duckdb")                          # for the database functions
```

## The JSON format

A file has three parts:

| Part | Content |
|---|---|
| `crs` | Coordinate reference system, `"EPSG:4326"` (WGS 84) |
| `vessels` | The logbook: vessels → trips → log events → catches (one entry per species: `LE_SPP`, `LE_KG`, `LE_EURO`) |
| `positions` | All TACSAT records, in one list |

Each position always has `VE_REF`. It gains `FT_REF` when matched to a trip, and `LE_ID` when matched to a log event. `SI_STATE` (`steaming`, `hauling` or `fishing`) records the validated activity.

Codes follow FAO standards wherever they exist:

| Field | Standard | Example |
|---|---|---|
| `LE_SPP` | FAO ASFIS 3-alpha species code | `HKE` |
| `LE_GEAR` | FAO ISSCFG gear code | `GNS` |
| `LE_DIV` | FAO fishing area, most detailed level available | `27.9.a`, `37.1.1` |
| `VE_COU`, `FT_DCOU`, `FT_LCOU` | ISO 3166-1 alpha-3 | `ESP` |
| `FT_DHAR`, `FT_LHAR` | UN/LOCODE | `ESVGO` |

`LE_MSZ` (mesh size) and `LE_RECT` (ICES rectangle) are optional: not all gears have a mesh, and ICES rectangles only exist in FAO area 27.

The schema, a small example and a larger set of small-scale dummy data are installed with the package:

```r
eflalo_schema_path()
eflalo_example_path()
eflalo_dummy_path()
```

The same data are available as datasets, as tables in the same form as the database:

```r
data(eflalo_example)
eflalo_dummy$catches
```

### Starting from tables

You can start from tables and create the JSON from them. Each dataset is a list of five data frames (`vessels`, `trips`, `log_events`, `catches`, `positions`); build your own in the same form and write it out:

```r
eflalo_json_write(eflalo_dummy, "dummy.json", pretty = TRUE)
eflalo_validate("dummy.json")
```

The datasets themselves are built this way: `data-raw/make_data.R` reads one CSV file per table from `data-raw/`, saves the datasets and writes the JSON files in `inst/extdata/`. To change the example data, edit the CSV files and re-run that script.

## Usage

```r
library(eflalojson)
library(dplyr)

con <- DBI::dbConnect(duckdb::duckdb(), "eflalo_tacsat.duckdb")

# load a JSON file (checked against the schema first): here the dummy data,
# or the path to your own file
eflalo_json_to_duckdb(eflalo_dummy_path(), con)

# work with the tables
tbl(con, "positions") |> count(VE_REF, SI_STATE)

# write results back, e.g. validated activity: here a simple speed rule
# for the trip left unvalidated in the dummy data
new_states <- tbl(con, "positions") |>
  filter(FT_REF == "TRIP012") |>
  transmute(VE_REF, SI_DATIM, SI_STATE = if_else(SI_SP < 3, "fishing", "steaming"))
rows_update(tbl(con, "positions"), new_states, by = c("VE_REF", "SI_DATIM"),
            in_place = TRUE, unmatched = "ignore")
# (if the results are a data frame in R, add copy = TRUE)

# export to JSON (checked against the schema afterwards)
duckdb_to_eflalo_json(con, "export.json")
duckdb_to_eflalo_json(con, "export_VES012.json", ve_ref = "VES012")

DBI::dbDisconnect(con, shutdown = TRUE)
```

## Example plots

Three functions show how to work with the data once it is in the database. Each filters (and, for the grid, aggregates) inside DuckDB with dplyr, collects only what it needs and returns a ggplot object you can change further.

```r
install.packages(c("ggplot2", "sf", "rnaturalearth", "rnaturalearthdata"))
# finer coastline, much better close to the coast (used automatically if installed):
install.packages("rnaturalearthhires", repos = "https://ropensci.r-universe.dev")

con <- DBI::dbConnect(duckdb::duckdb())
eflalo_json_to_duckdb(eflalo_dummy_path(), con)

plot_trips(con)                                         # tracks, with fishing highlighted
plot_trips(con, ft_ref = c("TRIP002", "TRIP003"))       # selected trips
plot_fishing_raster(con, bbox = c(-9.5, 42.1, -8.7, 42.7))   # fishing positions per 0.01 degree cell
plot_catch_by_vessel(con)                               # landings by species and vessel
plot_catch_by_vessel(con, value = "euro")
```

0.01 degree cells are about 1 km, so map a small area with `bbox`, or use a larger `cell_size`.

The positions in the dummy data are simulated (see `data-raw/simulate_positions.R`): Jose's logbook data has one end position per log event, and the tracks are built around those.

## GeoPackage for QGIS

`eflalo_json_to_gpkg()` writes a JSON file to a GeoPackage, which QGIS and other GIS software open directly (in QGIS, drag the file into the map or use *Layer → Add Layer → Add Vector Layer*):

```r
eflalo_json_to_gpkg(eflalo_dummy_path(), "dummy.gpkg")
eflalo_json_to_gpkg("partner_data.json", "partner_data.gpkg", overwrite = TRUE)
```

| Layer | Contents |
|---|---|
| `positions` | points, one per position, with all position fields |
| `tracks` | lines, one per trip (positions not matched to a trip: one per vessel per day), with first and last time and numbers of positions and fishing positions |
| `log_events` | points at each log event's end position (or start position), with its vessel and total landed weight and value |
| `vessels`, `trips`, `catches` | tables without geometry, for joins |

Times are stored in UTC. To write data from the database instead, collect the tables and use `eflalo_gpkg_write()`:

```r
tables <- lapply(c(vessels = "vessels", trips = "trips", log_events = "log_events",
                   catches = "catches", positions = "positions"),
                 function(t) collect(tbl(con, t)))
eflalo_gpkg_write(tables, "from_database.gpkg")
```

## Database tables

| Table | One row per | Key | Links to |
|---|---|---|---|
| `vessels` | vessel | `VE_REF` | – |
| `trips` | trip | `FT_REF` | `vessels` by `VE_REF` |
| `log_events` | log event | `LE_ID` | `trips` by `FT_REF` |
| `catches` | species in a log event | `LE_ID`, `LE_SPP` | `log_events` by `LE_ID` |
| `positions` | position | – | `vessels`, and optionally `trips` / `log_events` |

Dates and times are stored as timestamps with the vmstools names (`FT_DDATIM`, `FT_LDATIM`, `SI_DATIM`); `LE_CDAT` is a date. They are converted back to `DD/MM/YYYY` and `HH:MM` on export.

## Notes

- DuckDB allows only one process to write to a database file at a time, so each partner should keep their own database and exchange JSON files.
- The schema checks each value on its own. Links between records are checked by the database keys. Other consistency checks (for example catch dates within the trip) are not yet included.
- Field codes and formats follow the ICES [EFLALO & TACSAT format definitions](https://github.com/ices-eg/ICES-VMS-and-Logbook-Data-Call/blob/main/b_EFLALO%20%26%20TACSAT%20Formats.md).

## Licence

Copyright © International Council for the Exploration of the Sea (ICES).

- The R code is released under the [GNU General Public License](https://www.gnu.org/licenses/), version 2 or later (`GPL (>= 2)`), the same licence as [icesVMS](https://github.com/ices-tools-prod/icesVMS).
- The JSON Schema and the example and dummy data in `inst/` are released under [Creative Commons Attribution 4.0 International (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/).
