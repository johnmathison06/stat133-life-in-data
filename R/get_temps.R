#' Get daily high temperatures from Open-Meteo
#'
#' @param start_date First day, as a string like "2024-09-01".
#' @param end_date Last day, as a string like "2024-09-30".
#' @param latitude Latitude of the location. Defaults to Berkeley.
#' @param longitude Longitude of the location. Defaults to Berkeley.
#' @returns A data frame with one row per day and two columns:
#'   `date` (Date) and `temp_max` (numeric, degrees Fahrenheit).
#'
#' @examples
#' get_temps("2024-09-01", "2024-09-30")
#'
#' @export
get_temps <- function(start_date, end_date,
                      latitude = 37.87, longitude = -122.27) {
  if (length(start_date) != 1 || length(end_date) != 1) {
    stop("`start_date` and `end_date` must each be a single date.")
  }
  if (!is.character(start_date) || !is.character(end_date)) {
    stop("Dates must look like \"2024-09-01\".")
  }

  start <- as.Date(start_date, optional = TRUE)
  end <- as.Date(end_date, optional = TRUE)

  if (is.na(start) || is.na(end)) {
    stop("Dates must look like \"2024-09-01\".")
  }
  if (start > end) {
    stop("`start_date` must be on or before `end_date`.")
  }

  dat <- httr2::request("https://archive-api.open-meteo.com/v1/archive") |>
    httr2::req_url_query(
      latitude = latitude,
      longitude = longitude,
      start_date = format(start),
      end_date = format(end),
      daily = "temperature_2m_max",
      temperature_unit = "fahrenheit",
      timezone = "America/Los_Angeles"
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)

  data.frame(
    date = as.Date(dat$daily$time),
    temp_max = dat$daily$temperature_2m_max
  )
}