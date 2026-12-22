#' Map daily prices to series ids and build the append table
#'
#' @param daily output of [intervals_to_daily()]
#' @param tbl_id FUEL_PRICES table id
#' @param con connection to the database
#' @param schema database schema, defaults to "platform"
#' @return data frame with series_id, period_id, value, published
#' @keywords internal
prepare_append_table <- function(daily, tbl_id, con, schema = "platform") {
  series <- UMARaccessR::sql_get_series_from_table_id(tbl_id, con, schema)
  codes <- goriva_series_code(daily$station_id, daily$fuel)
  series_id <- series$id[match(codes, series$code)]
  if (anyNA(series_id)) {
    stop(sum(is.na(series_id)), " daily prices have no registered series, e.g. ",
         codes[which(is.na(series_id))[1]],
         "; run GORIVA_import_structure() with the same intervals first", call. = FALSE)
  }
  data.frame(series_id = series_id, period_id = daily$period_id,
             value = daily$value, published = Sys.time())
}

#' Import daily fuel prices
#'
#' Appends the noon price for every complete day after the last stored day,
#' up to [goriva_last_complete_day()]. Values already stored are skipped,
#' never overwritten. All data points go in one transaction.
#'
#' @param con connection to the database
#' @param intervals output of [goriva_get_history()]
#' @param schema database schema, defaults to "platform"
#' @param from first day to import; required when the table is empty
#'   (initial backfill), otherwise defaults to the day after the last stored day
#' @param until last day to import; capped at [goriva_last_complete_day()]
#' @return insert results, invisibly; NULL if there was nothing to import
#' @export
GORIVA_import_data_points <- function(con, intervals, schema = "platform",
                                      from = NULL, until = NULL) {
  auto <- is.null(from)
  complete <- goriva_last_complete_day(intervals)
  until <- if (is.null(until)) complete else min(as.Date(until), complete)
  tbl_id <- get_goriva_table_id(con, schema)
  if (is.null(from)) {
    last <- UMARaccessR::sql_get_last_period_from_table_id(con, tbl_id, schema)
    if (id_missing(last)) stop("FUEL_PRICES has no data yet; give `from` for the initial backfill",
                               call. = FALSE)
    from <- as.Date(last) + 1
  }
  from <- as.Date(from)
  if (from > until) {
    message("FUEL_PRICES: no new complete days")
    return(invisible(NULL))
  }
  daily <- intervals_to_daily(intervals, seq(from, until, by = "day"), goriva_config()$at)
  insert <- prepare_append_table(daily, tbl_id, con, schema)
  res <- DBI::dbWithTransaction(con, {
    r <- UMARimportR::append_data_points(con, insert, schema)
    if (sum(r$count) == 0 && auto)
      stop("FUEL_PRICES: no data points inserted; rolled back", call. = FALSE)
    r
  })
  skipped <- nrow(insert) - sum(res$count)
  message("FUEL_PRICES: ", sum(res$count), " data points, ", from, " to ", until,
          if (skipped > 0) paste0(" (", skipped, " already stored, skipped)"))
  invisible(res)
}
