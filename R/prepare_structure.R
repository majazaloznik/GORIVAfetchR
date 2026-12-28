#' Get the GORIVA source id, failing loudly if not registered
#' @keywords internal
get_goriva_source_id <- function(con, schema = "platform") {
  id <- UMARaccessR::sql_get_source_code_from_source_name(con, goriva_config()$source, schema)
  if (id_missing(id)) stop("GORIVA is not in the source table; run prepare_source_table() first",
                           call. = FALSE)
  id
}

#' Get the FUEL_PRICES table id, failing loudly if not registered
#' @keywords internal
get_goriva_table_id <- function(con, schema = "platform") {
  code <- goriva_config()$table_code
  id <- UMARaccessR::sql_get_table_id_from_table_code(con, code, schema)
  if (id_missing(id)) stop("Table ", code, " is not registered", call. = FALSE)
  id
}

#' Get the tab_dim_id of a named non-time dimension
#' @keywords internal
get_dim_id <- function(tbl_id, dimension, con, schema = "platform") {
  dims <- UMARaccessR::sql_get_non_time_dimensions_from_table_id(tbl_id, con, schema)
  id <- dims$id[dims$dimension == dimension]
  if (length(id) != 1) stop("Expected one '", dimension, "' dimension for table id ", tbl_id,
                            call. = FALSE)
  id
}

#' Station-fuel pairs that have at least one real price
#'
#' @param intervals output of [goriva_get_history()]
#' @param min_price prices below this are placeholders
#' @param max_ratio maximum ratio valid price ratio
#' @return data frame with station_id and fuel, sorted
#' @keywords internal
goriva_series_keys <- function(intervals, max_ratio  = GORIVA_PRICE_FACTOR) {
  x <- intervals[!is.na(intervals$price), ]
  x <- x[goriva_valid_price(x$price, format(x$from, "%Y-%m"), max_ratio), c("station_id", "fuel")]
  x <- unique(x)
  x <- x[order(as.integer(x$station_id), x$fuel), ]
  rownames(x) <- NULL
  x
}

#' Latest name and franchise of each station
#'
#' @inheritParams goriva_series_keys
#' @return data frame with station_id and station_label
#' @keywords internal
goriva_station_labels <- function(intervals) {
  x <- intervals[order(intervals$from), c("station_id", "station_name", "franchise")]
  x <- x[!duplicated(x$station_id, fromLast = TRUE), ]
  data.frame(station_id = x$station_id,
             station_label = paste0(x$station_name, " (", x$franchise, ")"))
}

#' Fail if intervals contain fuel codes missing from the fuel list
#' @keywords internal
check_fuels <- function(keys, fuels) {
  unknown <- setdiff(unique(keys$fuel), fuels$fuel)
  if (length(unknown) > 0)
    stop("Fuel codes not in goriva.si fuel list: ", paste(unknown, collapse = ", "), call. = FALSE)
  invisible(TRUE)
}

#' Prepare row for the `source` table
#'
#' @param con connection to the database
#' @param schema database schema, defaults to "platform"
#' @return data frame with id, name, name_long, url, or NULL if GORIVA exists
#' @export
prepare_source_table <- function(con, schema = "platform") {
  cfg <- goriva_config()
  if (!id_missing(UMARaccessR::sql_get_source_code_from_source_name(con, cfg$source, schema))) {
    message("GORIVA already listed in the source table.")
    return(NULL)
  }
  max_id <- DBI::dbGetQuery(con, sprintf("SELECT max(id) AS max FROM %s.source",
                                         DBI::dbQuoteIdentifier(con, schema)))$max
  data.frame(id = max_id + 1, name = cfg$source, name_long = cfg$source_long,
             url = cfg$source_url)
}

#' Prepare row for the `table` table
#'
#' @inheritParams prepare_source_table
#' @return data frame with code, name, source_id, url, notes, keep_vintage
#' @export
prepare_table_table <- function(con, schema = "platform") {
  cfg <- goriva_config()
  notes <- jsonlite::toJSON(list(
    data = cfg$csv_url,
    method = paste0("Price in force at ", cfg$at, " Europe/Ljubljana each day, ",
                    "from goriva.si price intervals (start inclusive, end exclusive)"),
    excluded = paste0("fuel not sold (empty price); prices more than ", GORIVA_PRICE_FACTOR,
                      "x above or below the median of all fuels that day ",
                      "(placeholders, entry errors); overlapping intervals cut at ",
                      "the start of the next one"),
    attribution = "Vir: goriva.si"), auto_unbox = TRUE)
  data.frame(code = cfg$table_code, name = cfg$table_name,
             source_id = get_goriva_source_id(con, schema), url = cfg$source_url,
             notes = as.character(notes), keep_vintage = FALSE)
}

#' Prepare row for the `category` table (single root category)
#'
#' @inheritParams prepare_source_table
#' @return data frame with id, name, source_id
#' @export
prepare_category_table <- function(con, schema = "platform") {
  data.frame(id = 0L, name = "goriva.si", source_id = get_goriva_source_id(con, schema))
}

#' Prepare row for the `category_table` table
#'
#' @inheritParams prepare_source_table
#' @return data frame with category_id, table_id, source_id
#' @export
prepare_category_table_table <- function(con, schema = "platform") {
  data.frame(category_id = 0L, table_id = get_goriva_table_id(con, schema),
             source_id = get_goriva_source_id(con, schema))
}

#' Prepare rows for the `table_dimensions` table
#'
#' Two non-time dimensions, station and fuel, plus the time dimension date.
#'
#' @inheritParams prepare_source_table
#' @return data frame with table_id, dimension, is_time
#' @export
prepare_table_dimensions_table <- function(con, schema = "platform") {
  data.frame(table_id = get_goriva_table_id(con, schema),
             dimension = c("station", "fuel", "date"),
             is_time = c(FALSE, FALSE, TRUE))
}

#' Prepare rows for the `dimension_levels` table
#'
#' @param intervals output of [goriva_get_history()]
#' @param fuels output of [goriva_get_fuels()]
#' @inheritParams prepare_source_table
#' @return data frame with tab_dim_id, level_value, level_text
#' @export
prepare_dimension_levels_table <- function(intervals, fuels, con, schema = "platform") {
  keys <- goriva_series_keys(intervals)
  check_fuels(keys, fuels)
  tbl_id <- get_goriva_table_id(con, schema)
  stations <- goriva_station_labels(intervals)
  stations <- stations[stations$station_id %in% keys$station_id, ]
  fuels <- fuels[fuels$fuel %in% keys$fuel, ]
  rbind(
    data.frame(tab_dim_id = get_dim_id(tbl_id, "station", con, schema),
               level_value = stations$station_id, level_text = stations$station_label),
    data.frame(tab_dim_id = get_dim_id(tbl_id, "fuel", con, schema),
               level_value = fuels$fuel, level_text = fuels$fuel_long_name))
}

#' Prepare row for the `unit` table
#' @return data frame with name
#' @export
prepare_unit_table <- function() {
  data.frame(name = goriva_config()$unit)
}

#' Prepare rows for the `series` table, one per station-fuel pair
#'
#' @inheritParams prepare_dimension_levels_table
#' @return data frame with table_id, name_long, unit_id, code, interval_id
#' @export
prepare_series_table <- function(intervals, fuels, con, schema = "platform") {
  keys <- goriva_series_keys(intervals)
  check_fuels(keys, fuels)
  unit_id <- UMARaccessR::sql_get_unit_id_from_unit_name(goriva_config()$unit, con, schema)
  if (id_missing(unit_id)) stop("Unit '", goriva_config()$unit, "' is not in the unit table",
                                call. = FALSE)
  stations <- goriva_station_labels(intervals)
  x <- merge(keys, stations, by = "station_id", sort = FALSE)
  x <- merge(x, fuels[c("fuel", "fuel_long_name")], by = "fuel", sort = FALSE)
  x <- x[order(as.integer(x$station_id), x$fuel), ]
  data.frame(table_id = get_goriva_table_id(con, schema),
             name_long = paste0(x$station_label, " - ", x$fuel_long_name),
             unit_id = unit_id,
             code = goriva_series_code(x$station_id, x$fuel),
             interval_id = "D")
}

#' Prepare rows for the `series_levels` table
#'
#' Station and fuel levels are segments 3 and 4 of each series code
#' (GORIVA--FUEL_PRICES--<station>--<fuel>--D).
#'
#' @inheritParams prepare_source_table
#' @return data frame with series_id, tab_dim_id, level_value
#' @export
prepare_series_levels_table <- function(con, schema = "platform") {
  tbl_id <- get_goriva_table_id(con, schema)
  series <- UMARaccessR::sql_get_series_from_table_id(tbl_id, con, schema)
  parts <- strsplit(series$code, "--", fixed = TRUE)
  rbind(
    data.frame(series_id = series$id, tab_dim_id = get_dim_id(tbl_id, "station", con, schema),
               level_value = vapply(parts, `[`, character(1), 3)),
    data.frame(series_id = series$id, tab_dim_id = get_dim_id(tbl_id, "fuel", con, schema),
               level_value = vapply(parts, `[`, character(1), 4)))
}
