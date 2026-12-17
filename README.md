# openmeteoR

R interface to the free [Open-Meteo](https://open-meteo.com/en/docs) weather APIs.

## Installation

```r
# install.packages("pak")
pak::pak("pbosetti/openmeteoR")   # from GitHub
pak::pak("local::.")              # or from a local clone (run in its folder)

library(openmeteoR)
```

`xts` is optional, needed only for `om_extract(..., xts = TRUE)`; add it with
`pak::pak("xts")`.

## Piped interface

```r
om <- open_meteo() %>%                     # timezone defaults to "auto" (local)
  om_location(46.07, 11.12) %>%            # call again (or pass vectors) for more points
  om_forecast(days = 3) %>%                # or om_interval("2020-01-01", "2020-12-31")
  om_timezone("Europe/Rome") %>%
  om_channels("temperature", "wind", "rain") %>%       # categories or channel names
  om_channels("precipitation_sum", block = "daily") %>%
  om_fetch()                               # one request

om                                         # summary of query and loaded blocks
om_extract(om, c("temperature_2m", "wind_speed_10m"), xts = TRUE)  # multi-column xts
om_extract(om, "precipitation_sum")        # block found from the channel
```

`om_channels()` accepts `"everything"`, categories (`soil`, `air_quality`,
`marine`, `wind`, `solar`, `precip`, `hydrology`, `cloud`, `humidity`,
`temperature`, `pressure`, `other`) or channel names; categories are expanded
for the API in use when fetching. `om_list_channels(api, block, category)`
lists what is available. `om_interval()` switches a forecast query older than
92 days to the `archive` API; `om_forecast()` switches back.

`om_fetch()` sends one request for all locations and channels, and never
re-queries an already fetched object unless `force = TRUE`; changing the query
with any verb drops the stale data. `om_extract()` returns a data frame (or an
`xts` series) with one column per requested channel, one per location when
there are several. Channels extracted together must belong to the same block
(e.g. all hourly); extract each block separately and `merge()` the `xts`
series if needed.

The same query can be given in one call:

```r
q <- open_meteo(46.07, 11.12, hourly = c("temperature_2m", "rain"),
                daily = "temperature_2m_max", start = "2024-06-01",
                end = "2024-06-30", api = "archive") |> om_fetch()
```

## Low-level interface

`om_get(api, ...)` passes `...` straight through as query parameters, so every
parameter in the Open-Meteo docs works as-is. Available APIs: `names(om_apis)`
(forecast, archive, historical_forecast, previous_runs, ensemble, seasonal,
climate, marine, air_quality, satellite, flood, elevation, geocoding).
Several latitude/longitude values return a list with one result per location.

```r
x <- om_get("forecast", latitude = 46.07, longitude = 11.12,
            hourly = c("temperature_2m", "precipitation"), timezone = "auto")
head(x$hourly)   # data frame, `time` is POSIXct in the location's timezone
om_get("geocoding", name = "Trento", count = 3)
om_get("elevation", latitude = c(46.07, 45), longitude = c(11.12, 11))
```
