# Tests for generate_report

test_that("generate_report rejects invalid data frames", {

  expect_error(generate_report("df"), "Input must be a nonempty data frame")

  expect_error(generate_report(data.frame()),
               "Input must be a nonempty data frame")
})

test_that("generate_report correctly checks text parameters", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  expect_error(generate_report(df, title = 123),
               "title must be a nonempty character string")

  expect_error(generate_report(df, title = ""),
               "title must be a nonempty character string")

  expect_error(generate_report(df, title = NULL), "Must provide report title")

  expect_error(generate_report(df, author = 123),
               "author must be a nonempty character string")

  expect_error(generate_report(df, output_file = NULL),
               "Must provide report file name")

  expect_error(generate_report(df, output_file = ""),
               "output_file must be a nonempty character string")
})

test_that("generate_report correctly checks include_metrics", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  expect_error(generate_report(df, include_metrics = "TRUE"),
               "include_metrics must be TRUE or FALSE")

  expect_error(generate_report(df, include_metrics = c(TRUE, FALSE)),
               "include_metrics must be TRUE or FALSE")
})

test_that("generate_report correctly checks output file paths", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  expect_error(generate_report(df, output_file = "report.pdf"),
               "Output file must have an .html extension")

  skip_if_not(rmarkdown::pandoc_available())

  invalid_path <- file.path(tempfile(), "report.html")

  expect_error(generate_report(df, output_file = invalid_path),
               "Output directory does not exist")
})

test_that("generate_report correctly checks custom sections", {

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  expect_error(generate_report(df, sections = "Results"),
               "Sections must be a list of report sections")

  expect_error(generate_report(df, sections = list("Results")),
               "Each section must have a heading, plot, and text component")

  expect_error(generate_report(df, sections = list(list(heading = 123,
                                                        plot = NULL,
                                                        text = NULL))),
               "Heading must be a nonempty character string")
})

test_that("generate_report creates an HTML report", {

  skip_if_not(rmarkdown::pandoc_available())

  # Sample data
  df <- data.frame(cases = c(100, 200, 300))

  output_file <- tempfile(fileext = ".html")

  result <- generate_report(df, title = "Test Disease Report",
                            author = "Jane Doe", output_file = output_file)

  expect_true(file.exists(result))

  expect_equal(normalizePath(result), normalizePath(output_file))

  unlink(output_file)
})

test_that("generate_report includes requested report content", {

  skip_if_not(rmarkdown::pandoc_available())

  # Sample data
  df <- data.frame(
    cases = c(100, 200, 300),
    deaths = c(10, 20, 30)
  )

  output_file <- tempfile(fileext = ".html")

  result <- generate_report(df, title = "Test Disease Report",
                            author = "Jane Doe", columns = "cases",
                            output_file = output_file)

  content <- paste(readLines(result, warn = FALSE), collapse = "\n")

  expect_true(grepl("Test Disease Report", content, fixed = TRUE))
  expect_true(grepl("Jane Doe", content, fixed = TRUE))
  expect_true(grepl("Disease Statistics", content, fixed = TRUE))

  expect_true(grepl("<td[^>]*>\\s*cases\\s*</td>", content))
  expect_false(grepl("<td[^>]*>\\s*deaths\\s*</td>", content))

  unlink(output_file)
})
