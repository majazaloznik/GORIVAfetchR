#' goriva.si table configuration
#' @keywords internal
goriva_config <- function() {
  list(source      = "GORIVA",
       source_long = "goriva.si - Ministrstvo za infrastrukturo in energetiko",
       source_url  = "https://goriva.si",
       table_code  = "FUEL_PRICES",
       table_name  = "Maloprodajne cene goriv na prodajnih mestih (cena ob 12:00)",
       unit        = "eur/l",
       at          = "12:00:00",
       csv_url     = "https://goriva.si/media/cene/{year}.csv")
}

#' Build goriva series codes
#' @keywords internal
goriva_series_code <- function(station_id, fuel) {
  paste("GORIVA", goriva_config()$table_code, station_id, fuel, "D", sep = "--")
}

#' TRUE if a lookup returned nothing (UMARaccessR uses both NULL and NA)
#' @keywords internal
id_missing <- function(id) is.null(id) || length(id) == 0 || is.na(id[1])
