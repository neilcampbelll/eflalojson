#' Example data, as tables
#'
#' The small example file ([eflalo_example_path()]) read into tables with
#' [eflalo_json_read()]. It covers every match level: positions matched to a
#' log event, to a trip only and to a vessel only, and a vessel with no trips.
#'
#' @format A named list of five tibbles, in the same form as the database
#'   tables:
#' \describe{
#'   \item{vessels}{2 vessels}
#'   \item{trips}{1 trip}
#'   \item{log_events}{2 log events}
#'   \item{catches}{3 catches, one row per species per log event}
#'   \item{positions}{6 positions}
#' }
#' @examples
#' eflalo_example$positions
"eflalo_example"

#' Small-scale fisheries dummy data, as tables
#'
#' The dummy data file ([eflalo_dummy_path()]) read into tables with
#' [eflalo_json_read()]: 12 Spanish small-scale vessels with one trip each, in
#' the Atlantic (FAO divisions 27.8.c and 27.9.a) and the Mediterranean
#' (37.1.1 and 37.1.2). Log events have end positions but no mesh size or ICES
#' rectangle. There are no positions.
#'
#' @format A named list of five tibbles, in the same form as the database
#'   tables:
#' \describe{
#'   \item{vessels}{12 vessels}
#'   \item{trips}{12 trips}
#'   \item{log_events}{15 log events}
#'   \item{catches}{33 catches, one row per species per log event}
#'   \item{positions}{0 positions}
#' }
#' @examples
#' eflalo_dummy$catches
#'
#' # write it out as JSON, or load it into a database
#' out <- tempfile(fileext = ".json")
#' eflalo_json_write(eflalo_dummy, out)
"eflalo_dummy"
