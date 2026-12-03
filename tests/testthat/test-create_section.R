# Tests for create_section function

test_that("Heading-only sections are supported", {
  result <- create_section(heading = "Further Analysis")

  expect_type(result, "list")
  expect_named(result, c("heading", "plot", "text"))
  expect_equal(result$heading, "Further Analysis")
  expect_null(result$plot)
  expect_null(result$text)
})

test_that("Text-only sections are supported", {
  result <- create_section(heading = "Background",
                           text = "This report examines infectious disease data.")

  expect_equal(result$heading, "Background")
  expect_null(result$plot)
  expect_equal(result$text, "This report examines infectious disease data.")
})

test_that("Single plot sections are supported", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  p <- visualize_data(df, type = "histogram", x = "cases")

  result <- create_section(heading = "Distribution of Cases", plot = p)

  # Values should be the same
  expect_equal(result$heading, "Distribution of Cases")
  expect_type(result$plot, "list")
  expect_length(result$plot, 1)
  expect_true(inherits(result$plot[[1]], "ggplot"))
  expect_identical(result$plot[[1]], p)
  expect_null(result$text)
})

test_that("Multiple plots and text are supported", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  # Sample plots
  p1 <- visualize_data(df, type = "histogram", x = "cases")
  p2 <- visualize_data(df, type = "box", x = "cases")

  result <- create_section(heading = "Distribution Analysis",
                           plot = list(p1, p2),
                           text = "These plots show the distribution of cases.")

  expect_equal(result$heading, "Distribution Analysis")
  expect_type(result$plot, "list")
  expect_length(result$plot, 2)

  # Both plots should be preserved in the correct order
  expect_identical(result$plot[[1]], p1)
  expect_identical(result$plot[[2]], p2)

  expect_equal(result$text, "These plots show the distribution of cases.")
})

test_that("Invalid section headings are rejected", {

  # Reject noncharacter headings
  expect_error(create_section(heading = 123),
               "Heading must be a nonempty character string")

  # Reject empty headings
  expect_error(create_section(heading = ""),
               "Heading must be a nonempty character string")

  # Reject headings containing only whitespace
  expect_error(create_section(heading = "   "),
               "Heading must be a nonempty character string")

  # Reject multiple headings
  expect_error(create_section(heading = c("Section 1", "Section 2")),
               "Heading must be a nonempty character string")

  # Reject NULL headings
  expect_error(create_section(heading = NULL),
               "Heading must be a nonempty character string")
})

test_that("Invalid plots are rejected", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  p <- visualize_data(df, type = "histogram", x = "cases")

  # Reject a non-ggplot object
  expect_error(create_section(heading = "Analysis", plot = "histogram"),
               "Plot must be a ggplot object or a list of ggplot objects")

  # Reject a list of invalid plot objects
  expect_error(create_section(heading = "Analysis", plot = list(1, 2)),
               "Plot must be a ggplot object or a list of ggplot objects")

  # Reject a list containing valid and invalid plot objects
  expect_error(create_section(heading = "Analysis", plot = list(p, "invalid")),
               "Plot must be a ggplot object or a list of ggplot objects")

  # Reject NULL elements within a plot list
  expect_error(create_section(heading = "Analysis", plot = list(p, NULL)),
               "Plot must be a ggplot object or a list of ggplot objects")
})

test_that("Invalid section text is rejected", {

  # Reject noncharacter text
  expect_error(create_section(heading = "Analysis", text = 123),
               "Text must be a nonempty character string")

  # Reject empty text
  expect_error(create_section(heading = "Analysis", text = ""),
               "Text must be a nonempty character string")

  # Reject text containing only whitespace
  expect_error(create_section(heading = "Analysis", text = "   "),
               "Text must be a nonempty character string")

  # Reject NA text
  expect_error(create_section(heading = "Analysis", text = NA_character_),
               "Text must be a nonempty character string")

  # Reject multiple text strings
  expect_error(create_section(heading = "Analysis",
                              text = c("Description 1", "Description 2")),
               "Text must be a nonempty character string")
})
