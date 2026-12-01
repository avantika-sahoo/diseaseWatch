# Tests for visualize_data

test_that("Invalid data frame inputs are rejected", {

  expect_error(
    visualize_data(data.frame(), x = "cases"),
    "Input must be a nonempty data frame"
  )

})

test_that("Unsupported visualization types are rejected", {

  df <- data.frame(cases = c(100, 200, 300))

  expect_error(
    visualize_data(df, type = "invalid", x = "cases"),
    "Unsupported visualization type"
  )

})

test_that("Invalid column selections are rejected", {

  df <- data.frame(
    cases = c(100, 200, 300),
    disease = c("COVID-19", "Influenza", "Measles")
  )

  expect_error(
    visualize_data(df),
    "x must be specified as a single character name"
  )

  expect_error(
    visualize_data(df, x = 1),
    "x must be specified as a single character name"
  )

  expect_error(
    visualize_data(df, x = "deaths"),
    "Selected column does not exist"
  )

  expect_error(
    visualize_data(df, x = "disease"),
    "Selected column must be numeric"
  )

})

test_that("Histogram is generated correctly", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  result <- visualize_data(df, type = "histogram", x = "cases")

  # Check if ggplot object is returned
  expect_true(inherits(result, "ggplot"))

  # Check that plot is a histogram
  expect_true(inherits(result$layers[[1]]$stat, "StatBin"))

  # Checks that correct number of observations are present
  built <- ggplot2::ggplot_build(result)
  expect_equal(sum(built$data[[1]]$count), nrow(df))

})

test_that("Box plot is generated correctly", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300, 400, 500))

  result <- visualize_data(df, type = "box", x = "cases")

  # Check if ggplot object is returned
  expect_true(inherits(result, "ggplot"))

  # Check that plot is a box plot
  expect_true(inherits(result$layers[[1]]$geom, "GeomBoxplot"))

  # Check that box plot statistics are correct
  built <- ggplot2::ggplot_build(result)
  expect_equal(built$data[[1]]$xmiddle, 300)
  expect_equal(built$data[[1]]$xmin, 100)
  expect_equal(built$data[[1]]$xlower, 200)
  expect_equal(built$data[[1]]$xmiddle, 300)
  expect_equal(built$data[[1]]$xupper, 400)
  expect_equal(built$data[[1]]$xmax, 500)

})

test_that("Scatter plot is generated correctly", {

  # Sample data
  df <- data.frame(
    cases = c(100, 200, 300),
    deaths = c(5, 10, 15)
  )

  result <- visualize_data(
    df, type = "scatter", x = "cases", y = "deaths"
  )

  # Check if ggplot object is returned
  expect_true(inherits(result, "ggplot"))

  # Check that plot is a scatter plot
  expect_true(inherits(result$layers[[1]]$geom, "GeomPoint"))

  # Check that scatter plot values are correct
  built <- ggplot2::ggplot_build(result)
  expect_equal(built$data[[1]]$x, df$cases)
  expect_equal(built$data[[1]]$y, df$deaths)

})

test_that("Bar chart is generated correctly", {

  # Sample data
  df <- data.frame(
    country = c("France", "India", "USA"),
    cases = c(100, 200, 300)
  )

  result <- visualize_data(
    df, type = "bar", x = "country", y = "cases"
  )

  # Check if ggplot object is returned
  expect_true(inherits(result, "ggplot"))

  # Check that plot is a bar chart
  expect_true(inherits(result$layers[[1]]$geom, "GeomCol"))

  # Check that bar chart values are correct
  built <- ggplot2::ggplot_build(result)
  expect_equal(built$data[[1]]$y, df$cases)

})
