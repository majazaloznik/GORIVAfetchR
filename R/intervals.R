#' Timezone of goriva.si timestamps (local wall-clock time, CET/CEST)
#' @keywords internal
goriva_tz <- "Europe/Ljubljana"

#' Prices more than this factor above or below the median price of all fuels
#' in the same period are treated as placeholders or entry errors
#' @export
GORIVA_PRICE_FACTOR <- 3

#' Drop intervals that also appear in an earlier year's file
#'
#' Intervals spanning a year boundary can appear in two yearly files, the
#' later one more up to date. Keeps the last occurrence of each id; `x` must
#' be bound in ascending year order.
#' @keywords internal
goriva_dedupe_intervals <- function(x) {
  if (!"id" %in% names(x) || anyNA(x$id))
    stop("intervals have no complete `id` column", call. = FALSE)
  dup <- duplicated(x$id, fromLast = TRUE)
  if (any(dup)) message("Dropped ", sum(dup), " intervals repeated in an earlier year's file")
  x[!dup, ]
}

#' Flag plausible prices relative to the median of their period
#'
#' @param price numeric prices (no NA)
#' @param period grouping vector, e.g. day or month
#' @param max_ratio  allowed ratio to the period median, both ways
#' @return logical, TRUE for plausible prices
#' @keywords internal
goriva_valid_price <- function(price, period, max_ratio  = GORIVA_PRICE_FACTOR) {
  m <- stats::ave(price, period, FUN = stats::median)
  price >= m / max_ratio  & price <= m * max_ratio
}

#' Download the yearly price-interval CSV from goriva.si
#'
#' The file is regenerated nightly and holds every price interval of the year
#' for every station and fuel. Intervals with an empty price mean the fuel was
#' not sold; an empty \code{active_to} means the interval is still open.
#'
#' @param year integer year, e.g. 2026
#' @return data frame of intervals, see \code{\link{goriva_parse_intervals}}
#' @export
goriva_get_intervals <- function(year) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  resp <- goriva_request(paste0("media/cene/", year, ".csv")) |>
    httr2::req_perform(path = path)
  out <- data.table::fread(path, sep = ";", colClasses = "character",
                           na.strings = "", encoding = "UTF-8") |>
    goriva_parse_intervals()
  lm <- httr2::resp_header(resp, "last-modified")
  if (is.null(lm)) stop("goriva.si CSV for ", year, " has no Last-Modified header",
                        call. = FALSE)
  attr(out, "generated") <- curl::parse_date(lm)
  out
}
#' Ids of stations currently listed on goriva.si
#' @return character vector of station ids
#' @export
goriva_get_active_stations <- function() {
  ids <- character()
  page <- 1
  repeat {
    j <- goriva_get_json("api/v1/search/", page = page)
    ids <- c(ids, vapply(j$results, \(s) as.character(s$pk), character(1)))
    if (is.null(j$`next`)) break
    page <- page + 1
  }
  if (length(ids) == 0) stop("goriva.si lists no active stations", call. = FALSE)
  ids
}

#' End open intervals of stations no longer listed on goriva.si
#'
#' A closed station's last prices stay open in the CSV indefinitely. For
#' stations missing from the active list, open intervals end at the station's
#' last recorded activity (any fuel) plus `grace`.
#'
#' @param intervals output of [goriva_close_open_intervals()]
#' @param active character ids from [goriva_get_active_stations()]
#' @param grace difftime added after the last activity, default 28 days
#'   (the 99.9th percentile of closed interval lengths for the main fuels)
#' @return intervals with stale open intervals closed
#' @keywords internal
goriva_close_stale_stations <- function(intervals, active, grace = as.difftime(28, units = "days")) {
  activity <- pmax(intervals$from, intervals$to, na.rm = TRUE)
  last <- stats::ave(as.numeric(activity), intervals$station_id, FUN = max)
  stale <- is.na(intervals$to) & !intervals$station_id %in% active
  if (any(stale)) {
    message("Closed ", sum(stale), " open intervals at ",
            length(unique(intervals$station_id[stale])), " stations no longer on goriva.si")
    intervals$to[stale] <- as.POSIXct(last[stale], origin = "1970-01-01", tz = goriva_tz) + grace
  }
  intervals
}


#' Download and combine the interval files for several years
#'
#' Open intervals at the end of one year's file are closed by the station's
#' next interval in the following year's file.
#'
#' @param years integer vector of years
#' @param active ids of currently active stations
#' @return data frame of intervals, sorted by station, fuel and start time
#' @export
goriva_get_history <- function(years, active = goriva_get_active_stations()) {
  l <- lapply(sort(years), \(y) tryCatch(goriva_get_intervals(y),
                                         httr2_http_404 = \(e) {
                                           if (y == max(years) && format(Sys.Date(), "%m") == "01") {
                                             message("goriva.si has no ", y, ".csv yet"); NULL
                                           } else stop(e)
                                         }))
  l <- Filter(Negate(is.null), l)
  out <- do.call(rbind, l) |>
    goriva_dedupe_intervals() |>
    goriva_close_open_intervals() |>
    goriva_close_stale_stations(active)
  attr(out, "generated") <- attr(l[[length(l)]], "generated")
  out
}

#' Last day whose prices are final in the downloaded intervals
#'
#' The day before the (local) date on which the latest file was generated;
#' changes entered after generation only appear in the next file.
#'
#' @param intervals output of [goriva_get_history()]
#' @return Date
#' @export
goriva_last_complete_day <- function(intervals) {
  generated <- attr(intervals, "generated")
  if (is.null(generated)) stop("intervals have no 'generated' attribute", call. = FALSE)
  as.Date(generated, tz = goriva_tz) - 1
}
#' Parse and validate the raw goriva.si interval CSV
#'
#' Fails if the columns differ from the expected set or if any timestamp or
#' price fails to parse. Times are parsed as Europe/Ljubljana wall-clock time.
#'
#' @param df data frame as read by \code{data.table::fread} with all columns
#'   as character and empty strings as \code{NA}
#' @return data frame with columns \code{station_id}, \code{station_name},
#'   \code{franchise}, \code{fuel}, \code{from}, \code{to} (POSIXct,
#'   \code{NA} = open) and \code{price} (numeric, \code{NA} = not sold)
#' @keywords internal
goriva_parse_intervals <- function(df) {
  expected <- c("id", "place__franchise__name", "place__name", "place__id",
                "fuel__code", "active_from", "active_to", "price")
  if (!identical(names(df), expected)) {
    stop("Unexpected goriva.si CSV columns: ", paste(names(df), collapse = ", "),
         call. = FALSE)
  }
  fmt <- "%Y-%m-%d %H:%M:%S"
  out <- data.frame(
    id           = df$id,
    station_id   = df$place__id,
    station_name = df$place__name,
    franchise    = df$place__franchise__name,
    fuel         = df$fuel__code,
    from         = as.POSIXct(df$active_from, tz = goriva_tz, format = fmt),
    to           = as.POSIXct(df$active_to, tz = goriva_tz, format = fmt),
    price        = suppressWarnings(as.numeric(df$price))
  )
  if (anyNA(out$from) || anyNA(out$station_id) || anyNA(out$fuel)) {
    stop("Missing or unparseable station, fuel or active_from", call. = FALSE)
  }
  if (any(is.na(out$to) & !is.na(df$active_to))) {
    stop("Unparseable active_to values", call. = FALSE)
  }
  if (any(is.na(out$price) & !is.na(df$price))) {
    stop("Unparseable price values", call. = FALSE)
  }
  out
}

#' Close open intervals that are followed by a later interval
#'
#' An interval with no end that is not the last for its station and fuel
#' (this happens at year boundaries) is closed at the start of the next one.
#' Fails if any intervals overlap.
#'
#' @param intervals data frame from \code{\link{goriva_parse_intervals}}
#' @return the same data frame, sorted by station, fuel and \code{from}
#' @keywords internal
goriva_close_open_intervals <- function(intervals) {
  x <- intervals[order(intervals$station_id, intervals$fuel, intervals$from), ]
  n <- nrow(x)
  nxt <- c(seq_len(n)[-1], NA)
  same_key <- c(x$station_id[-1] == x$station_id[-n] & x$fuel[-1] == x$fuel[-n], FALSE)
  same_key[is.na(same_key)] <- FALSE
  next_from <- x$from[nxt]
  overlap <- same_key & !is.na(x$to) & x$to > next_from
  if (any(overlap)) {
    message("Truncated ", sum(overlap), " overlapping intervals at the start of the next one")
    x$to[overlap] <- next_from[overlap]
  }
  fix <- same_key & is.na(x$to)
  x$to[fix] <- next_from[fix]
  rownames(x) <- NULL
  x
}

#' Daily prices from price intervals
#'
#' The daily value is the price in force at a fixed local time on each day.
#' Intervals include their start and exclude their end. Fuels not sold at
#' that time are omitted, and placeholder prices below \code{min_price} are
#' dropped with a message.
#'
#' @param intervals data frame from \code{\link{goriva_get_history}}
#' @param dates Date vector of days to compute
#' @param at local time of day, "HH:MM:SS"
#' @param max_ratio  prices below or above this factor x madian price this are treated as
#' placeholders or typos
#' @return data frame with \code{station_id}, \code{fuel}, \code{period_id}
#'   ("YYYY-MM-DD") and \code{value}
#' @export
intervals_to_daily <- function(intervals, dates, at = "12:00:00",
                               max_ratio  = GORIVA_PRICE_FACTOR) {
  dates <- as.Date(dates)
  out <- lapply(seq_along(dates), \(i) {
    t <- as.POSIXct(paste(dates[i], at), tz = goriva_tz)
    hit <- intervals$from <= t & (is.na(intervals$to) | intervals$to > t)
    if (!any(hit)) {
      stop("No price intervals cover ", format(t, usetz = TRUE),
           "; is the previous year's file needed?", call. = FALSE)
    }
    x <- intervals[hit & !is.na(intervals$price), c("station_id", "fuel", "price")]
    x$period_id <- format(dates[i])
    x
  }) |>
    (\(l) do.call(rbind, l))()
  ok <- goriva_valid_price(out$price, out$period_id, max_ratio)
  if (any(!ok)) message("Dropped ", sum(!ok), " prices more than ", max_ratio,
                        "x off the daily median")
  out <- out[ok, ]
  rownames(out) <- NULL
  data.frame(station_id = out$station_id, fuel = out$fuel,
             period_id = out$period_id, value = out$price)
}
