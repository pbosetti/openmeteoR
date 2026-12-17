test_that("verbs build the query step by step", {
  q <- open_meteo() %>%
    om_location(46, 11) %>%
    om_location(c(45, 44), c(9, 8)) %>%
    om_forecast(days = 3) %>%
    om_timezone("Europe/Rome") %>%
    om_channels("wind", "temperature_2m") %>%
    om_channels("temperature_2m", "rain") %>%
    om_channels("precip", block = "daily")
  expect_equal(q$query$latitude, c(46, 45, 44))
  expect_equal(q$query$forecast_days, 3)
  expect_equal(q$query$timezone, "Europe/Rome")
  expect_equal(q$query$hourly, c("wind", "temperature_2m", "rain"))
  expect_equal(q$query$daily, "precip")
  expect_equal(open_meteo()$query$timezone, "auto")
  expect_output(print(open_meteo()), "location: none")
})

test_that("om_interval and om_forecast switch API and clear each other", {
  q <- open_meteo(46, 11) %>% om_forecast(days = 3, past_days = 1)
  expect_message(q <- om_interval(q, "2020-01-01", "2020-01-31"), "archive")
  expect_equal(q$api, "archive")
  expect_null(q$query$forecast_days)
  expect_null(q$query$past_days)
  expect_equal(q$query$end_date, as.Date("2020-01-31"))
  q <- om_forecast(q)
  expect_equal(q$api, "forecast")
  expect_null(q$query$start_date)
  recent <- om_interval(open_meteo(46, 11), Sys.Date() - 3)
  expect_equal(recent$api, "forecast")
  expect_equal(recent$query$end_date, Sys.Date() - 3)
  expect_equal(om_interval(open_meteo(api = "marine"), "2020-01-01")$api, "marine")
})

test_that("verbs validate input and drop stale data", {
  q <- open_meteo(46, 11)
  expect_error(om_location(q, 95, 11))
  expect_error(om_location(q, c(46, 47), 11))
  expect_error(om_channels(q, "wind", block = "yearly"))
  expect_error(om_interval(q, "2020-02-01", "2020-01-01"))
  expect_error(om_fetch(open_meteo()), "om_location")
  q$data <- list(list())
  expect_null(om_timezone(q)$data)
})

test_that("channel catalog and expansion", {
  ch <- om_list_channels("forecast", "hourly")
  expect_true(all(c("temperature_2m", "wind_speed_10m") %in% ch$channel))
  expect_false(any(names(openmeteoR:::om_categories) %in% om_list_channels(NULL)$channel))
  wind <- openmeteoR:::om_expand("wind", "forecast", "hourly")
  expect_true("wind_speed_10m" %in% wind)
  expect_true(all(grepl("wind", wind)))
  expect_equal(openmeteoR:::om_expand(c("rain", "temperature_850hPa"), "forecast", "hourly"),
               c("rain", "temperature_850hPa"))
  expect_setequal(openmeteoR:::om_expand(c("everything", "rain_sum"), "forecast", "daily"),
                  om_list_channels("forecast", "daily")$channel)
  expect_error(openmeteoR:::om_expand("marine", "forecast", "hourly"), "No 'marine'")
  expect_equal(unique(om_list_channels("marine", "hourly", "marine")$category), "marine")
  all <- om_list_channels(NULL)
  cat_of <- function(ch) all$category[match(ch, all$channel)]
  expect_equal(cat_of(c("sea_salt_aerosol", "wind_wave_height", "wind_speed_10m",
                        "shortwave_radiation", "soil_temperature_0cm", "precipitation")),
               c("air_quality", "marine", "wind", "solar", "soil", "precip"))
})

test_that("live piped fetch with categories", {
  skip_on_cran()
  skip_if_offline("api.open-meteo.com")
  q <- open_meteo() %>%
    om_location(46.07, 11.12) %>%
    om_forecast(days = 1) %>%
    om_channels("wind") %>%
    om_channels("temperature_2m_max", block = "daily") %>%
    om_fetch()
  w <- om_extract(q, "wind_speed_10m", xts = TRUE)
  expect_equal(nrow(w), 24)
  expect_equal(nrow(om_extract(q, block = "daily")), 1)
})
