# Category of a channel: the first pattern matching its name wins.
om_categories <- c(
  soil = "^soil_",
  air_quality = "pm10|pm2_5|carbon|nitrogen|sulphur|ozone|dust|aerosol|ammonia|methane|pollen|aqi|formaldehyde|glyoxal|peroxyacyl",
  marine = "(^|_)wave|swell|ocean_|sea_|invert_barometer",
  wind = "wind",
  solar = "radiation|irradiance|sunshine|daylight|sunrise|sunset|uv_index|is_day",
  precip = "precipitation|rain|showers|snow|hail",
  hydrology = "discharge|runoff|evapotranspiration",
  cloud = "cloud",
  humidity = "humidity|dew_point|vapour",
  temperature = "temperature",
  pressure = "pressure",
  other = "."
)

#' List available channels
#'
#' Channels offered by each API and block, as listed in the Open-Meteo docs,
#' with the category [om_channels()] accepts for them. The list is bundled
#' with the package (regenerate with `data-raw/channels.R`); pressure-level
#' channels (e.g. `temperature_850hPa`) are not listed but can be requested
#' by name.
#'
#' @param api One of `names(om_apis)`; `NULL` for all.
#' @param block A block such as `"hourly"` or `"daily"`; `NULL` for all.
#' @param category A category such as `"wind"`; `NULL` for all.
#' @return A data frame with columns `api`, `block`, `channel`, `category`
#'   and `label`.
#' @export
#' @examples
#' om_list_channels("forecast", "daily", "wind")
#' unique(om_list_channels()$category)
om_list_channels <- function(api = "forecast", block = NULL, category = NULL) {
  x <- utils::read.csv(system.file("extdata", "channels.csv", package = "openmeteoR"))
  pat <- vapply(x$channel, function(ch) which(vapply(om_categories, grepl, TRUE, ch))[1],
                integer(1))
  x$category <- names(om_categories)[pat]
  x <- x[c("api", "block", "channel", "category", "label")]
  keep <- (is.null(api) | x$api %in% api) & (is.null(block) | x$block %in% block) &
    (is.null(category) | x$category %in% category)
  `rownames<-`(x[keep, ], NULL)
}

# Expands "everything" and category names into channels of `api`/`block`;
# other names (exact channels, pressure-level channels) pass through.
om_expand <- function(tokens, api, block) {
  if (!any(tokens %in% c("everything", names(om_categories)))) return(tokens)
  cat <- om_list_channels(api, block)
  unique(unlist(lapply(tokens, function(t) {
    if (t == "everything") sel <- cat$channel
    else if (t %in% names(om_categories)) sel <- cat$channel[cat$category == t]
    else return(t)
    if (length(sel) == 0) stop("No '", t, "' channels in ", api, " ", block, ".")
    sel
  })))
}
