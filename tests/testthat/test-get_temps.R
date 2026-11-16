test_that("get_temps returns date and temp_max columns of the right types", {
  temps <- get_temps("2024-09-01", "2024-09-30")
  expect_equal(names(temps), c("date", "temp_max"))
  expect_s3_class(temps$date, "Date")
  expect_type(temps$temp_max, "double")
})

test_that("get_temps returns only dates in the range asked for", {
  temps <- get_temps("2024-09-01", "2024-09-30")
  expect_true(all(temps$date >= as.Date("2024-09-01")))
  expect_true(all(temps$date <= as.Date("2024-09-30")))
})

test_that("get_temps returns one row per day with no repeated dates", {
  temps <- get_temps("2024-09-01", "2024-09-30")
  expect_equal(nrow(temps), 30)
  expect_true(all(!duplicated(temps$date)))
})

test_that("get_temps returns one row when start and end are the same day", {
  temps <- get_temps("2024-09-15", "2024-09-15")
  expect_equal(nrow(temps), 1)
})

test_that("get_temps errors on a date that isn't a date", {
  expect_error(get_temps("hello", "2024-09-30"), "must look like")
})

test_that("get_temps errors when given more than one start date", {
  expect_error(
    get_temps(c("2024-09-01", "2024-09-02"), "2024-09-30"),
    "single date"
  )
})

test_that("get_temps errors when start is after end", {
  expect_error(get_temps("2024-09-30", "2024-09-01"), "on or before")
})

test_that("get_temps errors when dates are numbers instead of strings", {
  expect_error(get_temps(2024, 2025), "must look like")
})