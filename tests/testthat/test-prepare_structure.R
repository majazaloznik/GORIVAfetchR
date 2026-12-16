fuels_fixture <- data.frame(fuel = c("95", "dizel"), fuel_name = c("NMB-95", "Dizel"),
                            fuel_long_name = c("95-oktanski motorni bencin",
                                               "Standardno dizelsko gorivo"))

test_that("series keys keep only pairs with a real price", {
  x <- make_intervals(c("10", "10", "2", "3"), c("95", "dizel", "95", "95"),
                      "2026-07-01 00:00:00", NA, c(1.5, NA, 1.4, 0.001))
  expect_equal(goriva_series_keys(x),
               data.frame(station_id = c("2", "10"), fuel = c("95", "95")))
})

test_that("station label uses the latest name", {
  x <- make_intervals(c("1", "1"), "95",
                      c("2026-01-01 00:00:00", "2026-06-01 00:00:00"), NA, 1.5)
  x$station_name <- c("OLD", "NEW")
  expect_equal(goriva_station_labels(x)$station_label, "NEW (F)")
})

test_that("unknown fuel codes fail", {
  keys <- data.frame(station_id = "1", fuel = c("95", "xyz"))
  expect_error(check_fuels(keys, fuels_fixture), "xyz")
})

test_that("series codes have five segments with station and fuel in 3 and 4", {
  code <- goriva_series_code("2379", "dizel-premium")
  expect_equal(code, "GORIVA--FUEL_PRICES--2379--dizel-premium--D")
  expect_equal(strsplit(code, "--", fixed = TRUE)[[1]][3:4], c("2379", "dizel-premium"))
})

test_that("table notes record method and attribution", {
  local_mocked_bindings(get_goriva_source_id = function(...) 99L)
  x <- prepare_table_table(con = NULL)
  expect_false(x$keep_vintage)
  notes <- jsonlite::fromJSON(x$notes)
  expect_match(notes$method, "12:00:00")
  expect_equal(notes$attribution, "Vir: goriva.si")
})
