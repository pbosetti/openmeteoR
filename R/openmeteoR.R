#' Open-Meteo API endpoints
#'
#' Named vector of the base URLs queried by [om_get()].
#' @export
om_apis <- c(
  forecast = "https://api.open-meteo.com/v1/forecast",
  archive = "https://archive-api.open-meteo.com/v1/archive",
  historical_forecast = "https://historical-forecast-api.open-meteo.com/v1/forecast",
  previous_runs = "https://previous-runs-api.open-meteo.com/v1/forecast",
  ensemble = "https://ensemble-api.open-meteo.com/v1/ensemble",
  seasonal = "https://seasonal-api.open-meteo.com/v1/seasonal",
  climate = "https://climate-api.open-meteo.com/v1/climate",
  marine = "https://marine-api.open-meteo.com/v1/marine",
  air_quality = "https://air-quality-api.open-meteo.com/v1/air-quality",
  satellite = "https://satellite-api.open-meteo.com/v1/archive",
  flood = "https://flood-api.open-meteo.com/v1/flood",
  elevation = "https://api.open-meteo.com/v1/elevation",
  geocoding = "https://geocoding-api.open-meteo.com/v1/search"
)

#' Query an Open-Meteo API
#'
#' Sends the query parameters documented at <https://open-meteo.com/en/docs>
#' (and the sibling pages for each API) and parses the JSON reply.
#'
#' @param api Which API to call, one of `names(om_apis)`.
#' @param ... Query parameters, named as in the Open-Meteo docs. Vectors are
#'   sent comma-separated (e.g. `hourly = c("temperature_2m", "rain")`, or
#'   several `latitude`/`longitude` values); logicals as `true`/`false`.
#' @return For one location, the reply as a list in which every time-series
#'   block (`hourly`, `daily`, `current`, `minutely_15`, ...) is a data frame
#'   whose `time` column is `POSIXct` (in the reply's timezone) or `Date`.
#'   For several locations, a list of those. For `"geocoding"`, a data frame
#'   of matches (`NULL` if none).
#' @export
#' @examples
#' \dontrun{
#' x <- om_get("forecast", latitude = 46.07, longitude = 11.12,
#'             hourly = c("temperature_2m", "precipitation"),
#'             timezone = "auto")
#' head(x$hourly)
#' om_get("geocoding", name = "Trento", count = 3)
#' }
om_get <- function(api = names(om_apis), ...) {
  api <- match.arg(api)
  params <- lapply(list(...), function(v) {
    if (is.logical(v)) v <- tolower(v)
    paste(v, collapse = ",")
  })
  resp <- httr2::request(om_apis[[api]]) |>
    httr2::req_url_query(!!!params) |>
    httr2::req_error(body = function(r) httr2::resp_body_json(r)$reason) |>
    httr2::req_perform()
  om_parse(httr2::resp_body_string(resp), api)
}

om_parse <- function(txt, api) {
  if (api == "geocoding") {
    return(jsonlite::fromJSON(txt)$results)
  }
  # Keep objects as lists so a multi-location reply stays one list per location.
  x <- jsonlite::fromJSON(txt, simplifyDataFrame = FALSE)
  if (is.null(names(x))) lapply(x, om_tidy) else om_tidy(x)
}

om_tidy <- function(x) {
  tz <- if (is.null(x$timezone)) "GMT" else x$timezone
  for (k in names(x)) {
    t <- if (is.list(x[[k]]) && !endsWith(k, "_units")) x[[k]]$time
    if (is.null(t)) next
    x[[k]]$time <- if (is.numeric(t)) {
      as.POSIXct(t, tz = tz) # timeformat = "unixtime"
    } else if (all(nchar(t) == 10)) {
      as.Date(t)
    } else {
      as.POSIXct(t, tz = tz, format = "%Y-%m-%dT%H:%M")
    }
    x[[k]] <- list2DF(x[[k]])
  }
  x
}
