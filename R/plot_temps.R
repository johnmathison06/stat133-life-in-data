#' Plot yearly summaries of daily high temperatures
#'
#' @param temps A data frame from get_temps(), with columns date and temp_max.
#' @param stat Which yearly summary to plot: "mean", "max", or "min".
#' @returns A ggplot object.
#'
#' @examples
#' temps <- get_temps("1995-09-01", "1995-09-30")
#' plot_temps(temps, stat = "max")
#'
#' @importFrom rlang .data
#' @export
plot_temps <- function(temps, stat = "mean") {
  if (length(stat) != 1 || !stat %in% c("mean", "max", "min")) {
    stop("`stat` must be one of \"mean\", \"max\", or \"min\".")
  }
  if (!all(c("date", "temp_max") %in% names(temps))) {
    stop("`temps` must have columns `date` and `temp_max`.")
  }

  summary_fun <- switch(stat, mean = mean, max = max, min = min)
  temps$year <- as.integer(format(temps$date, "%Y"))
  yearly <- stats::aggregate(temp_max ~ year, data = temps, FUN = summary_fun)

  ggplot2::ggplot(yearly, ggplot2::aes(x = .data$year, y = .data$temp_max)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::labs(x = "Year", y = paste(stat, "daily high (deg F)"))
}