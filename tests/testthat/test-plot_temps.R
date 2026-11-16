temps <- data.frame(
  date = as.Date(c("1995-09-01", "1995-09-02", "2024-09-01", "2024-09-02")),
  temp_max = c(70, 80, 75, 85)
)

test_that("plot_temps returns a ggplot", {
  p <- plot_temps(temps, stat = "mean")
  expect_true(inherits(p, "ggplot"))
})

test_that("plot_temps plots one point per year", {
  p <- plot_temps(temps, stat = "max")
  expect_equal(nrow(p$data), 2)
  expect_true(all(p$data$temp_max == c(80, 85)))
})

test_that("plot_temps works with a single year", {
  p <- plot_temps(temps[1:2, ], stat = "min")
  expect_equal(nrow(p$data), 1)
})

test_that("plot_temps errors on an unknown stat", {
  expect_error(plot_temps(temps, stat = "median"), "must be one of")
})

test_that("plot_temps errors when columns are missing", {
  expect_error(plot_temps(data.frame(x = 1), stat = "mean"), "must have columns")
})