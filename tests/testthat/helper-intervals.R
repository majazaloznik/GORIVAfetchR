make_intervals <- function(station_id, fuel, from, to, price) {
  tz <- "Europe/Ljubljana"
  data.frame(station_id = station_id, station_name = "X", franchise = "F",
             fuel = fuel,
             from = as.POSIXct(from, tz = tz), to = as.POSIXct(to, tz = tz),
             price = price)
}
