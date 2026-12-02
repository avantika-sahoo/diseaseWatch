# Tests for visualize_data

test_that("Invalid data frame inputs are rejected", {

  expect_error(
    visualize_data(data.frame(), x = "cases"),
    "Input must be a nonempty data frame"
  )

})

test_that("Unsupported visualization types are rejected", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  expect_error(
    visualize_data(df, type = "invalid", x = "cases"),
    "Unsupported visualization type"
  )

})

test_that("Invalid column selections are rejected", {

  # Sample data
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

test_that("Choropleth map is generated correctly", {

  # Sample data
  df <- data.frame(
    country = c("USA", "India", "France"),
    cases = c(100, 200, 300)
  )

  result <- visualize_data(
    df, type = "choropleth", x = "country", y = "cases"
  )

  # Check if ggplot object is returned
  expect_true(inherits(result, "ggplot"))

  # Check that plot is choropleth map
  expect_true(inherits(result$layers[[1]]$geom, "GeomSf"))

  # Check that geographic data is retained
  expect_true(inherits(result$data, "sf"))

  # Check that choropleth values are correct
  expect_equal( result$data$value[result$data$iso_a3_eh == "USA"], 100)
  expect_equal(result$data$value[result$data$iso_a3_eh == "IND"], 200)
  expect_equal(result$data$value[result$data$iso_a3_eh == "FRA"], 300)

})

test_that("Unmatched geographic entries generate a warning", {

  # Sample data
  df <- data.frame(
    country = c("USA", "Diamond Princess"),
    cases = c(100, 200)
  )

  expect_warning(visualize_data(df, type = "choropleth", x = "country",
                                y = "cases"), "Unmatched geographic entries")

})

test_that("Choropleth requires column with country names", {

  # Sample data
  df <- data.frame(
    country = c(1, 2, 3),
    cases = c(100, 200, 300)
  )

  expect_error(
    visualize_data(df, type = "choropleth", x = "country", y = "cases"),
    "Selected x column must contain country names")

})

test_that("Choropleth rejects data with no matching countries", {

  # Sample data
  df <- data.frame(
    country = c("Diamond Princess", "MS Zaandam"),
    cases = c(100, 200)
  )

  expect_error(visualize_data(df, type = "choropleth", x = "country", y = "cases"),
               "No countries could be matched to geographic boundaries")

})

test_that("Choropleth rejects duplicate country codes", {

  # Sample data
  df <- data.frame(
    country = c("USA", "United States"),
    cases = c(100, 200)
  )

  expect_error(visualize_data(df, type = "choropleth", x = "country", y = "cases"),
               "Duplicate country codes found in selected data"
  )

})

test_that("Plot titles and axis labels are applied correctly", {

  # Sample data
  df <- data.frame(
    cases = c(100, 200, 300),
    deaths = c(5, 10, 15)
  )

  result <- visualize_data(df, type = "scatter", x = "cases", y = "deaths",
                           title = "Cases and Deaths", x_label = "Total Cases",
                           y_label = "Total Deaths")

  # Check that custom labels are applied correctly
  expect_equal(result$labels$title, "Cases and Deaths")
  expect_equal(result$labels$x, "Total Cases")
  expect_equal(result$labels$y, "Total Deaths")

})

test_that("Default labels are preserved without customization", {

  # Sample data
  df <- data.frame(
    cases = c(100, 200, 300),
    deaths = c(5, 10, 15)
  )

  result <- visualize_data(df, type = "scatter", x = "cases", y = "deaths")

  labels <- ggplot2::get_labs(result)

  expect_equal(labels$x, "cases")
  expect_equal(labels$y, "deaths")
  expect_null(labels$title)

})

test_that("Custom choropleth titles are applied correctly", {

  # Sample data
  df <- data.frame(
    country = c("USA", "India", "France"),
    cases = c(100, 200, 300)
  )

  result <- visualize_data(df, type = "choropleth", x = "country", y = "cases",
                           title = "Worldwide COVID-19 Cases")

  expect_equal(result$labels$title, "Worldwide COVID-19 Cases")

})

test_that("Invalid plot labels are rejected", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  # Reject non-character titles and labels
  expect_error(visualize_data(df, x = "cases", title = 123),
               "title must be a single character string")

  expect_error(visualize_data(df, x = "cases", x_label = 123),
               "x_label must be a single character string")

  expect_error(visualize_data(df, x = "cases", y_label = 123),
               "y_label must be a single character string")

  # Reject multiple labels for single parameter
  expect_error(visualize_data(df, x = "cases", title = c("Cases", "Deaths")),
               "title must be a single character string")

  expect_error(visualize_data(df, x = "cases", x_label = c("Cases", "Deaths")),
               "x_label must be a single character string")

  expect_error(visualize_data(df, x = "cases", y_label = c("Cases", "Deaths")),
               "y_label must be a single character string")

})
