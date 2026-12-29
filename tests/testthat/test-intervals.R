

test_that("parse validates columns and types", {
  raw <- data.frame(id = "1", place__franchise__name = "F", place__name = "S",
                    place__id = "2016", fuel__code = "95",
                    active_from = "2026-07-01 00:00:00",
                    active_to = NA_character_, price = "1.523")
  x <- goriva_parse_intervals(raw)
  expect_equal(x$price, 1.523)
  expect_true(is.na(x$to))
  expect_equal(attr(x$from, "tzone"), "Europe/Ljubljana")
  expect_error(goriva_parse_intervals(raw[-1]), "Unexpected goriva.si CSV columns")
  expect_error(goriva_parse_intervals(transform(raw, price = "1,5")),
               "Unparseable price")
  expect_error(goriva_parse_intervals(transform(raw, active_from = "x")),
               "active_from")
})

test_that("empty price parses as NA (fuel not sold)", {
  raw <- data.frame(id = "1", place__franchise__name = "F", place__name = "S",
                    place__id = "1951", fuel__code = "95",
                    active_from = "2026-01-05 09:05:00",
                    active_to = "2026-05-25 10:50:40", price = NA_character_)
  expect_true(is.na(goriva_parse_intervals(raw)$price))
})

test_that("open intervals are closed by the next interval at year boundary", {
  x <- make_intervals(c("1", "1", "2"), "95",
                      c("2025-12-20 00:00:00", "2026-01-05 00:00:00", "2026-01-01 00:00:00"),
                      c(NA, NA, NA), c(1.4, 1.5, 1.6))
  y <- goriva_close_open_intervals(x)
  expect_equal(y$to[1], as.POSIXct("2026-01-05 00:00:00", tz = "Europe/Ljubljana"))
  expect_true(is.na(y$to[2]))
  expect_true(is.na(y$to[3]))
})

test_that("overlapping intervals are truncated with a message", {
  x <- make_intervals(c("1", "1"), "95",
                      c("2026-01-01 00:00:00", "2026-01-02 00:00:00"),
                      c("2026-01-03 00:00:00", NA), c(1.4, 1.5))
  expect_message(y <- goriva_close_open_intervals(x), "Truncated 1 overlapping")
  expect_equal(y$to[1], y$from[2])
})

test_that("daily price is the price in force at `at`", {
  x <- make_intervals("1", "95",
                      c("2026-07-01 00:00:00", "2026-07-02 12:00:00"),
                      c("2026-07-02 12:00:00", NA), c(1.4, 1.5))
  d <- intervals_to_daily(x, as.Date(c("2026-07-01", "2026-07-02", "2026-07-03")))
  expect_equal(d$value, c(1.4, 1.5, 1.5))     # start included, end excluded
  expect_equal(d$period_id, c("2026-07-01", "2026-07-02", "2026-07-03"))
  d2 <- intervals_to_daily(x, as.Date("2026-07-02"), at = "11:59:59")
  expect_equal(d2$value, 1.4)
})

test_that("not-sold fuels are omitted and placeholders dropped", {
  x <- make_intervals(c("1", "2", "3"), "95", "2026-07-01 00:00:00", NA,
                      c(NA, 0.001, 1.5))
  expect_message(d <- intervals_to_daily(x, as.Date("2026-07-01")),
                 "Dropped 1 price")
  expect_equal(d$station_id, "3")
})

test_that("uncovered dates fail loudly", {
  x <- make_intervals("1", "95", "2026-01-05 00:00:00", NA, 1.5)
  expect_error(intervals_to_daily(x, as.Date("2026-01-02")), "previous year")
})

test_that("live CSV downloads and parses", {
  skip_on_ci()
  skip_if_offline("goriva.si")
  x <- goriva_get_intervals(2026)
  expect_gt(nrow(x), 1000)
  expect_true(all(c("95", "dizel") %in% x$fuel))
})

test_that("prices far from the daily median are dropped", {
  x <- make_intervals(as.character(1:5), "95", "2026-07-01 00:00:00", NA,
                      c(1020, 1.5, 1.4, 1.6, 0.001))
  expect_message(d <- intervals_to_daily(x, as.Date("2026-07-01")), "Dropped 2 prices")
  expect_equal(d$station_id, c("2", "3", "4"))
})


test_that("plausibility is relative to the period median", {
  expect_equal(goriva_valid_price(c(1, 1, 1, 2.9, 3.1, 0.34, 0.33), rep("d", 7)),
               c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))   # median 1: [1/3, 3]
  expect_equal(goriva_valid_price(c(10, 10, 31), rep("d", 3)),
               c(TRUE, TRUE, FALSE))                            # moves with level
})

test_that("overlapping intervals are truncated with a message", {
  x <- make_intervals(c("1", "1"), "95",
                      c("2026-01-01 00:00:00", "2026-01-02 00:00:00"),
                      c("2026-01-03 00:00:00", NA), c(1.4, 1.5))
  expect_message(y <- goriva_close_open_intervals(x), "Truncated 1 overlapping")
  expect_equal(y$to[1], y$from[2])
})

test_that("intervals repeated across yearly files keep the later version", {
  x <- make_intervals("1", "95", "2020-10-05 00:00:00", c(NA, "2025-01-03 00:00:00"), 1.5)
  x$id <- c("7", "7")
  expect_message(y <- goriva_dedupe_intervals(x), "Dropped 1")
  expect_false(is.na(y$to))
})

test_that("dedupe fails without ids", {
  x <- make_intervals("1", "95", "2026-07-01 00:00:00", NA, 1.5)
  x$id <- NULL
  expect_error(goriva_dedupe_intervals(x), "no complete `id`")
})

test_that("open intervals of delisted stations end after last activity plus grace", {
  x <- make_intervals(c("1", "1", "2"), c("95", "100", "95"),
                      c("2024-01-01 00:00:00", "2024-03-01 00:00:00", "2024-01-01 00:00:00"),
                      c(NA, "2024-04-01 00:00:00", NA), c(1.5, 1.8, 1.5))
  expect_message(y <- goriva_close_stale_stations(x, active = "2"), "Closed 1 open")
  expect_equal(y$to[1], as.POSIXct("2024-04-29 00:00:00", tz = "Europe/Ljubljana"))
  expect_true(is.na(y$to[3]))                     # active station untouched
})
