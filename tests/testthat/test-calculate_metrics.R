# Tests for calculate_metrics

test_that("Invalid data frame inputs are rejected", {

  expect_error(
    calculate_metrics("invalid"),
    "Input must be a nonempty data frame"
  )

  expect_error(
    calculate_metrics(c(1, 2, 3)),
    "Input must be a nonempty data frame"
  )

  expect_error(
    calculate_metrics(data.frame()),
    "Input must be a nonempty data frame"
  )

})

test_that("Numeric columns are automatically selected", {

  df <- data.frame(
    disease = c("COVID-19", "Influenza"),
    cases = c(100, 200),
    deaths = c(5, 10)
  )

  result <- calculate_metrics(df)

  expect_equal(result$variable, c("cases", "deaths"))

})

test_that("Users can select specific numeric columns", {

  df <- data.frame(
    cases = c(100, 200),
    deaths = c(5, 10),
    recovered = c(80, 160)
  )

  expect_equal(
    calculate_metrics(df, columns = "cases")$variable,
    "cases"
  )

  expect_equal(
    calculate_metrics(df, columns = c("cases", "deaths"))$variable,
    c("cases", "deaths")
  )

})

test_that("Nonexistent columns are rejected", {

  df <- data.frame(
    cases = c(100, 200)
  )

  expect_error(
    calculate_metrics(df, columns = "deaths"),
    "One or more selected columns do not exist"
  )

})

test_that("Nonnumeric columns are rejected", {

  df <- data.frame(
    disease = c("COVID-19", "Influenza"),
    cases = c(100, 200)
  )

  expect_error(
    calculate_metrics(df, columns = "disease"),
    "All selected columns must be numeric"
  )

})

test_that("Datasets without numeric columns are rejected", {

  df <- data.frame(
    disease = c("COVID-19", "Influenza")
  )

  expect_error(
    calculate_metrics(df),
    "No columns selected for analysis"
  )

})

test_that("Invalid column arguments are rejected", {

  df <- data.frame(
    cases = c(100, 200)
  )

  expect_error(
    calculate_metrics(df, columns = 1),
    "Columns must be specified as character names"
  )

  expect_error(
    calculate_metrics(df, columns = NA_character_),
    "Columns must be specified as character names"
  )

})

test_that("Statistics are calculated correctly", {

  df <- data.frame(
    cases = c(100, 200, 600),
    deaths = c(5, 10, 15)
  )

  result <- calculate_metrics(df)

  expect_equal(nrow(result), 2)
  expect_equal(result$total, c(900, 30))
  expect_equal(result$mean, c(300, 10))
  expect_equal(result$median, c(200, 10))
  expect_equal(result$min, c(100, 5))
  expect_equal(result$max, c(600, 15))
  expect_equal(result$sd, c(sqrt(70000), 5))
  expect_equal(result$variance, c(70000, 25))

})

test_that("Missing values are handled correctly", {

  df <- data.frame(
    cases = c(100, NA, 300),
    deaths = c(NA_real_, NA_real_, NA_real_),
    recovered = c(NA, 80, NA)
  )

  result <- calculate_metrics(df)

  expect_equal(result$total, c(400, NA, 80))
  expect_equal(result$mean, c(200, NA, 80))
  expect_equal(result$median, c(200, NA, 80))
  expect_equal(result$min, c(100, NA, 80))
  expect_equal(result$max, c(300, NA, 80))
  expect_equal(result$sd, c(sqrt(20000), NA, NA))
  expect_equal(result$variance, c(20000, NA, NA))

})
