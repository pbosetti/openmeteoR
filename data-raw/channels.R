# Regenerates inst/extdata/channels.csv by scraping the Open-Meteo docs pages,
# whose channel checkboxes have id "<channel>_<block>" and a readable label.
# Run from the package root: Rscript data-raw/channels.R
pages <- c(
  forecast = "", archive = "historical-weather-api",
  historical_forecast = "historical-forecast-api", ensemble = "ensemble-api",
  seasonal = "seasonal-forecast-api", climate = "climate-api",
  marine = "marine-weather-api", air_quality = "air-quality-api",
  satellite = "satellite-radiation-api", flood = "flood-api"
)
blocks <- "_(minutely_15|hourly|daily|current|weekly|monthly)$"

scrape <- function(api, page) {
  html <- paste(readLines(paste0("https://open-meteo.com/en/docs/", page),
                          warn = FALSE), collapse = "")
  ids <- regmatches(html, gregexpr('id="[a-z0-9_]+" role="checkbox"', html))[[1]]
  ids <- unique(sub('id="([a-z0-9_]+)".*', "\\1", ids))
  ids <- ids[grepl(blocks, ids)]
  lab <- regmatches(html, gregexpr('for="[a-z0-9_]+">(<!--[^>]*-->)*[^<]*', html))[[1]]
  lab <- setNames(sub(".*-->", "", lab), sub('for="([a-z0-9_]+)".*', "\\1", lab))
  data.frame(api = api, block = sub(paste0(".*", blocks), "\\1", ids),
             channel = sub(blocks, "", ids), label = unname(lab[ids]))
}

out <- do.call(rbind, Map(scrape, names(pages), pages))
stopifnot(nrow(out) > 500, !anyNA(out$label))
write.csv(out, "inst/extdata/channels.csv", row.names = FALSE)
