#' Drop placeholder prices (goriva.si uses e.g. 0.001 for "no price")
#' @export
GORIVA_MIN_PRICE <- 0.5

#' @keywords internal
goriva_auth <- function(req) req  # swap point: add credentials here later

#' @keywords internal
goriva_request <- function(path, ...) {
  httr2::request("https://goriva.si") |>
    httr2::req_url_path_append(path) |>
    httr2::req_url_query(...) |>
    httr2::req_user_agent("GORIVAfetchR (UMAR; contact: <your email>)") |>
    httr2::req_retry(
      max_tries = 3,
      is_transient = \(resp) httr2::resp_status(resp) %in% c(502L, 503L, 504L)
    ) |>
    goriva_auth()
}

#' @keywords internal
goriva_get_json <- function(path, ...) {
  goriva_request(path, ...) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
}

#' @keywords internal
goriva_get_fuels <- function() {
  x <- goriva_get_json("api/v1/fuel/")
  data.frame(
    fuel           = vapply(x, \(f) f$code, character(1)),
    fuel_name      = vapply(x, \(f) f$name, character(1)),
    fuel_long_name = vapply(x, \(f) f$long_name, character(1))
  )
}
