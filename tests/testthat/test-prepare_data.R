test_that("last complete day is the day before local generation date", {
  x <- make_intervals("1", "95", "2026-12-01 00:00:00", NA, 1.5)
  attr(x, "generated") <- as.POSIXct("2026-12-15 01:24:30", tz = "GMT")  # 02:24 local
  expect_equal(goriva_last_complete_day(x), as.Date("2026-12-14"))
  attr(x, "generated") <- as.POSIXct("2026-12-14 23:30:00", tz = "GMT")  # 00:30 local, 15th
  expect_equal(goriva_last_complete_day(x), as.Date("2026-12-14"))
  attr(x, "generated") <- NULL
  expect_error(goriva_last_complete_day(x), "generated")
})

test_that("append table maps codes to series ids and fails on unknown series", {
  local_mocked_bindings(
    sql_get_series_from_table_id = function(...) data.frame(
      id = c(11L, 12L),
      code = c("GORIVA--FUEL_PRICES--1--95--D", "GORIVA--FUEL_PRICES--2--95--D")),
    .package = "UMARaccessR")
  daily <- data.frame(station_id = c("2", "1"), fuel = "95",
                      period_id = "2026-12-14", value = c(1.5, 1.4))
  out <- prepare_append_table(daily, 1L, con = NULL)
  expect_equal(out$series_id, c(12L, 11L))
  expect_named(out, c("series_id", "period_id", "value", "published"))
  daily$station_id[1] <- "3"
  expect_error(prepare_append_table(daily, 1L, con = NULL), "1 daily prices have no registered")
})

test_that("import computes days after last stored up to last complete day", {
  x <- make_intervals("1", "95", "2026-12-01 00:00:00", NA, 1.5)
  attr(x, "generated") <- as.POSIXct("2026-12-15 01:24:30", tz = "GMT")
  captured <- NULL
  local_mocked_bindings(get_goriva_table_id = function(...) 1L,
                        prepare_append_table = function(daily, ...) {
                          captured <<- daily
                          data.frame(series_id = 1L, period_id = daily$period_id,
                                     value = daily$value, published = Sys.time())
                        })
  local_mocked_bindings(sql_get_last_period_from_table_id = function(...) "2026-12-12",
                        .package = "UMARaccessR")
  local_mocked_bindings(append_data_points = function(con, df, schema)
    data.frame(count = rep(1L, nrow(df))), .package = "UMARimportR")
  local_mocked_bindings(dbWithTransaction = function(conn, code) code, .package = "DBI")
  GORIVA_import_data_points(con = NULL, intervals = x)
  expect_equal(unique(captured$period_id), c("2026-12-13", "2026-12-14"))
})

test_that("import does nothing when up to date and needs `from` when empty", {
  x <- make_intervals("1", "95", "2026-12-01 00:00:00", NA, 1.5)
  attr(x, "generated") <- as.POSIXct("2026-12-15 01:24:30", tz = "GMT")
  local_mocked_bindings(get_goriva_table_id = function(...) 1L)
  local_mocked_bindings(sql_get_last_period_from_table_id = function(...) "2026-12-14",
                        .package = "UMARaccessR")
  expect_message(expect_null(GORIVA_import_data_points(NULL, x)), "no new complete days")
  local_mocked_bindings(sql_get_last_period_from_table_id = function(...) NULL,
                        .package = "UMARaccessR")
  expect_error(GORIVA_import_data_points(NULL, x), "give `from`")
})
