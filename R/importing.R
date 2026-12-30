#' Import (or refresh) structural metadata for goriva.si fuel prices
#'
#' Safe to run repeatedly: all inserts are ON CONFLICT DO NOTHING, so a re-run
#' only registers new stations, fuels and station-fuel series. Run before
#' every data import, with the same intervals.
#'
#' @param con connection to the database
#' @param intervals output of [goriva_get_history()]
#' @param fuels output of [goriva_get_fuels()]; fetched if NULL
#' @param schema database schema, defaults to "platform"
#' @return list of insert results, invisibly
#' @export
GORIVA_import_structure <- function(con, intervals, fuels = NULL, schema = "platform") {
  if (is.null(fuels)) fuels <- goriva_get_fuels()
  res <- list()
  source_table <- prepare_source_table(con, schema)
  if (!is.null(source_table))
    res$source <- UMARimportR::insert_new_source(con, source_table, schema)
  res$table <- UMARimportR::insert_new_table_table(con, prepare_table_table(con, schema), schema)
  res$category <- UMARimportR::insert_new_category(con, prepare_category_table(con, schema), schema)
  res$category_table <- UMARimportR::insert_new_category_table(
    con, prepare_category_table_table(con, schema), schema)
  res$table_dimensions <- UMARimportR::insert_new_table_dimensions(
    con, prepare_table_dimensions_table(con, schema), schema)
  tbl_id <- get_goriva_table_id(con, schema)
  existing <- UMARaccessR::sql_get_series_from_table_id(tbl_id, con, schema)$code
  series <- prepare_series_table(intervals, fuels, con, schema)
  series <- series[!series$code %in% existing, ]

  if (nrow(series) > 0) {
    res$dimension_levels <- UMARimportR::insert_new_dimension_levels(
      con, prepare_dimension_levels_table(intervals, fuels, con, schema), schema)
    res$unit <- UMARimportR::insert_new_unit(con, prepare_unit_table(), schema)
    res$series <- UMARimportR::insert_new_series(con, series, schema)
    sl <- prepare_series_levels_table(con, schema)
    new_ids <- UMARaccessR::sql_get_series_from_table_id(tbl_id, con, schema)
    sl <- sl[sl$series_id %in% new_ids$id[new_ids$code %in% series$code], ]
    res$series_levels <- UMARimportR::insert_new_series_levels(con, sl, schema)
  } else {
    message("FUEL_PRICES: no new series")
  }
  purrr::iwalk(res, \(r, nm) message(nm, ": ", sum(r$count), " new row(s)"))
  invisible(res)
}
