#' Pipeable query builders
#'
#' Each verb modifies an `open_meteo` object (see [open_meteo()]) and returns
#' it, dropping any data already fetched since the query changed.
#'
#' * `om_location()` adds one or more points (call it again to add more).
#' * `om_forecast()` asks for `days` of forecast (plus `past_days`), clearing
#'   any interval; an `"archive"` query is moved to the `"forecast"` API.
#' * `om_interval()` asks for the dates `start` to `end`, clearing any
#'   forecast length; a `"forecast"` query starting more than 92 days ago
#'   (the forecast API limit) is moved to the `"archive"` API.
#' * `om_timezone()` sets the timezone of the returned times.
#' * `om_channels()` adds channels to a block: names, categories or
#'   `"everything"` (see [om_list_channels()]).
#'
#' @param x An `open_meteo` object.
#' @param latitude,longitude Coordinates in degrees, vectors of equal length.
#' @param days,past_days Days of forecast after, and of data before, today.
#' @param start,end Dates (`Date` or `"YYYY-MM-DD"`); `end` defaults to `start`.
#' @param tz Timezone name (e.g. `"Europe/Rome"`), `"GMT"`, or `"auto"` for
#'   the local timezone of each location.
#' @param ... Channel names, categories or `"everything"`.
#' @param block Block the channels belong to: `"hourly"`, `"daily"`,
#'   `"current"`, `"minutely_15"`, `"weekly"` or `"monthly"`.
#' @return The modified `open_meteo` object.
#' @name om_verbs
#' @examples
#' q <- open_meteo() |>
#'   om_location(46.07, 11.12) |>
#'   om_forecast(days = 3) |>
#'   om_timezone("Europe/Rome") |>
#'   om_channels("temperature", "wind") |>
#'   om_channels("precipitation_sum", block = "daily")
#' q
#' \dontrun{
#' q <- om_fetch(q)
#' }
NULL

#' @rdname om_verbs
#' @export
om_location <- function(x, latitude, longitude) {
  stopifnot(
    inherits(x, "open_meteo"), is.numeric(latitude), is.numeric(longitude),
    length(latitude) == length(longitude), length(latitude) > 0,
    abs(latitude) <= 90, abs(longitude) <= 180
  )
  om_set(x, list(latitude = c(x$query$latitude, latitude),
              longitude = c(x$query$longitude, longitude)))
}

#' @rdname om_verbs
#' @export
om_forecast <- function(x, days = 7, past_days = 0) {
  if (x$api == "archive") x$api <- "forecast"
  om_set(x, list(forecast_days = days, past_days = past_days,
              start_date = NULL, end_date = NULL))
}

#' @rdname om_verbs
#' @export
om_interval <- function(x, start, end = start) {
  start <- as.Date(start)
  end <- as.Date(end)
  stopifnot(start <= end)
  if (x$api == "forecast" && start < Sys.Date() - 92) {
    message("Start date older than 92 days: using the 'archive' API.")
    x$api <- "archive"
  }
  om_set(x, list(start_date = start, end_date = end,
              forecast_days = NULL, past_days = NULL))
}

#' @rdname om_verbs
#' @export
om_timezone <- function(x, tz = "auto") {
  om_set(x, list(timezone = tz))
}

#' @rdname om_verbs
#' @export
om_channels <- function(x, ..., block = "hourly") {
  block <- match.arg(block, om_blocks)
  om_set(x, stats::setNames(list(union(x$query[[block]], c(...))), block))
}

om_blocks <- c("hourly", "daily", "current", "minutely_15", "weekly", "monthly")

# Updates query fields (a NULL value removes one) and drops stale data.
om_set <- function(x, fields) {
  stopifnot(inherits(x, "open_meteo"))
  x$query <- utils::modifyList(x$query, fields)
  x$data <- NULL
  x
}
