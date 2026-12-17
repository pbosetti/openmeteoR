#' Define an Open-Meteo query
#'
#' Builds an `open_meteo` object holding location, period and channels. No
#' request is made until [om_fetch()]. Every argument is optional, so the
#' object can also be built step by step with [om_location()],
#' [om_forecast()]/[om_interval()], [om_timezone()] and [om_channels()].
#'
#' @param latitude,longitude Coordinates; vectors of equal length for several
#'   locations (still a single request).
#' @param hourly,daily,current Channels: names as in the Open-Meteo docs (e.g.
#'   `"temperature_2m"`), categories (e.g. `"wind"`) or `"everything"`; see
#'   [om_list_channels()]. Expanded for the API in use when fetching.
#' @param start,end Period (`Date` or `"YYYY-MM-DD"`), sent as
#'   `start_date`/`end_date`. Leave `NULL` to use the API default period.
#' @param api One of `names(om_apis)`.
#' @param timezone Timezone of the returned times; `"auto"` is the local
#'   timezone of each location.
#' @param ... Further query parameters (e.g. `models`, `past_days`,
#'   `forecast_days`, `temperature_unit`).
#' @return An object of class `open_meteo`.
#' @export
#' @examples
#' q <- open_meteo(46.07, 11.12, hourly = c("temperature_2m", "wind"),
#'                 daily = "temperature_2m_max")
#' q
#' \dontrun{
#' q <- om_fetch(q)
#' om_extract(q, "wind_speed_10m", xts = TRUE)
#' }
open_meteo <- function(latitude = NULL, longitude = NULL, hourly = NULL,
                       daily = NULL, current = NULL, start = NULL, end = NULL,
                       api = "forecast", timezone = "auto", ...) {
  api <- match.arg(api, names(om_apis))
  x <- structure(list(api = api, query = list(timezone = timezone, ...), data = NULL),
                 class = "open_meteo")
  if (!is.null(latitude) || !is.null(longitude)) x <- om_location(x, latitude, longitude)
  x$query <- c(x$query, Filter(Negate(is.null), list(
    hourly = hourly, daily = daily, current = current,
    start_date = start, end_date = end
  )))
  x
}

#' Run the query of an `open_meteo` object
#'
#' Expands channel categories for the API in use, then sends one request for
#' all locations and channels and stores the reply in the object. Already
#' fetched objects are returned unchanged unless `force`.
#'
#' @param x An `open_meteo` object.
#' @param force Re-query even if data are already loaded.
#' @return `x` with its data loaded.
#' @export
om_fetch <- function(x, force = FALSE) {
  stopifnot(inherits(x, "open_meteo"))
  if (is.null(x$query$latitude)) stop("No location: use om_location() first.")
  if (is.null(x$data) || force) {
    q <- x$query
    for (b in intersect(names(q), om_blocks)) q[[b]] <- om_expand(q[[b]], x$api, b)
    d <- do.call(om_get, c(list(x$api), q))
    # Always one element per location.
    x$data <- if (is.null(names(d))) d else list(d)
  }
  x
}

#' Extract channels from a fetched `open_meteo` object
#'
#' @param x A fetched `open_meteo` object.
#' @param channels Channel names; `NULL` for all channels of the block.
#' @param block Block to read (`"hourly"`, `"daily"`, `"current"`, ...).
#'   `NULL` picks the finest-resolution block holding all `channels`.
#' @param xts Return an `xts` series instead of a data frame (needs the
#'   'xts' package).
#' @return A data frame with a `time` column and one column per channel, or
#'   an `xts` object; a list of those, one per location, for several
#'   locations.
#' @export
om_extract <- function(x, channels = NULL, block = NULL, xts = FALSE) {
  stopifnot(inherits(x, "open_meteo"))
  if (is.null(x$data)) stop("No data loaded: call om_fetch() first.")
  if (xts && !requireNamespace("xts", quietly = TRUE)) {
    stop("Package 'xts' is needed for `xts = TRUE`.")
  }
  out <- lapply(x$data, function(d) {
    blocks <- names(d)[vapply(d, is.data.frame, logical(1))]
    if (!is.null(block)) blocks <- intersect(block, blocks)
    blocks <- Filter(function(b) all(channels %in% names(d[[b]])), blocks)
    if (length(blocks) == 0) {
      stop("No ", if (is.null(block)) "block" else paste0("'", block, "' block"),
           " with channels: ", paste(channels, collapse = ", "))
    }
    df <- d[[blocks[which.max(vapply(d[blocks], nrow, integer(1)))]]]
    if (!is.null(channels)) df <- df[c("time", channels)]
    if (xts) xts::xts(df[-1], order.by = df$time) else df
  })
  if (length(out) == 1) out[[1]] else out
}

#' @export
print.open_meteo <- function(x, ...) {
  q <- x$query
  cat("<open_meteo>", x$api, "\n")
  cat("  location:", if (is.null(q$latitude)) "none" else
    paste0("(", q$latitude, ", ", q$longitude, ")"), "\n")
  for (k in setdiff(names(q), c("latitude", "longitude"))) {
    cat("  ", k, ": ", paste(q[[k]], collapse = ", "), "\n", sep = "")
  }
  if (is.null(x$data)) {
    cat("  data: not fetched\n")
  } else {
    d <- x$data[[1]]
    b <- names(d)[vapply(d, is.data.frame, logical(1))]
    cat("  data:", paste0(b, " [", vapply(d[b], nrow, integer(1)), "]"), "\n")
  }
  invisible(x)
}
