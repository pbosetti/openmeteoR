fixture <- function(n_loc = 1) {
  q <- open_meteo(rep(46, n_loc), rep(11, n_loc), hourly = c("t", "rain"),
                  daily = "t", start = as.Date("2026-01-01"), end = "2026-01-01")
  one <- '{"timezone":"GMT",
    "hourly":{"time":["2026-01-01T00:00","2026-01-01T01:00"],"t":[1,2],"rain":[0,0.5]},
    "daily":{"time":["2026-01-01"],"t":[3]}}'
  txt <- if (n_loc == 1) one else paste0("[", paste(rep(one, n_loc), collapse = ","), "]")
  d <- openmeteoR:::om_parse(txt, "forecast")
  q$data <- if (is.null(names(d))) d else list(d)
  q
}

test_that("open_meteo stores the query without fetching", {
  q <- open_meteo(46, 11, daily = "t", start = "2026-01-01", timezone = "auto")
  expect_s3_class(q, "open_meteo")
  expect_null(q$data)
  expect_equal(q$query$start_date, "2026-01-01")
  expect_null(q$query$hourly)
  expect_error(om_extract(q), "om_fetch")
  expect_output(print(q), "not fetched")
})

test_that("om_fetch does not re-query loaded objects", {
  q <- fixture()
  expect_identical(om_fetch(q), q) # would fail offline/differ if it queried
})

test_that("om_extract picks blocks and channels", {
  q <- fixture()
  expect_named(om_extract(q), c("time", "t", "rain")) # finest block = hourly
  expect_named(om_extract(q, "rain"), c("time", "rain"))
  expect_s3_class(om_extract(q, "t", block = "daily")$time, "Date")
  expect_error(om_extract(q, "rain", block = "daily"), "'daily' block")
  expect_error(om_extract(q, "nope"), "No block")
  expect_length(om_extract(fixture(2), "t"), 2)
  expect_output(print(q), "hourly \\[2\\]")
})

test_that("om_extract returns xts", {
  skip_if_not_installed("xts")
  x <- om_extract(fixture(), c("t", "rain"), xts = TRUE)
  expect_s3_class(x, "xts")
  expect_equal(dim(x), c(2L, 2L))
  expect_equal(as.numeric(x$rain), c(0, 0.5))
})

test_that("live fetch", {
  skip_on_cran()
  skip_if_offline("api.open-meteo.com")
  q <- om_fetch(open_meteo(46.07, 11.12, hourly = "temperature_2m",
                           start = Sys.Date(), end = Sys.Date()))
  expect_equal(nrow(om_extract(q)), 24)
})
