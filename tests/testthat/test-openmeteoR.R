test_that("time-series blocks become data frames with parsed times", {
  txt <- '{"timezone":"Europe/Rome",
    "hourly_units":{"time":"iso8601","t":"°C"},
    "hourly":{"time":["2026-01-01T00:00","2026-01-01T01:00"],"t":[1.5,null]},
    "daily":{"time":["2026-01-01"],"t_max":[3]},
    "current":{"time":"2026-01-01T00:15","t":2}}'
  x <- openmeteoR:::om_parse(txt, "forecast")
  expect_s3_class(x$hourly, "data.frame")
  expect_equal(x$hourly$t, c(1.5, NA))
  expect_equal(attr(x$hourly$time, "tzone"), "Europe/Rome")
  expect_equal(format(x$hourly$time[2]), "2026-01-01 01:00:00")
  expect_s3_class(x$daily$time, "Date")
  expect_equal(nrow(x$current), 1)
  expect_equal(x$hourly_units$time, "iso8601")
})

test_that("multi-location replies give one element per location", {
  txt <- '[{"timezone":"GMT","daily":{"time":["2026-01-01"],"t":[1]}},
           {"timezone":"GMT","daily":{"time":["2026-01-01"],"t":[2]}}]'
  x <- openmeteoR:::om_parse(txt, "forecast")
  expect_length(x, 2)
  expect_equal(x[[2]]$daily$t, 2)
})

test_that("live forecast, geocoding and API errors work", {
  skip_on_cran()
  skip_if_offline("api.open-meteo.com")
  x <- om_get("forecast", latitude = 46.07, longitude = 11.12,
              hourly = c("temperature_2m", "precipitation"),
              daily = "temperature_2m_max", forecast_days = 1)
  expect_equal(nrow(x$hourly), 24)
  expect_s3_class(x$daily$time, "Date")
  expect_equal(om_get("geocoding", name = "Trento", count = 1)$name, "Trento")
  expect_error(om_get("forecast", latitude = 46, longitude = 11, hourly = "bogus"),
               "Invalid value")
})
