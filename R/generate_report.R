#' @name generate_report
#' @title Create a report from the data
#' @param df A nonempty dataframe
#' @param title Character string for the report title
#' @param author Character string for the author of the report
#' @param columns Optional character vector specifying which numeric columns
#'   to analyze in calculate_metrics. If NULL, all numeric columns are chosen.
#' @param include_metrics Logical data type to indicate whether or not to
#'   include dataset metrics in the report
#' @param sections A list of lists containing the section heading, optional plots, and
#'   optional text
#' @param output_file Character string for the file name of the report
#' @description  This function generates a report containing information about
#'   the data. This report includes a title, and optionally includes the author,
#'   statistical metrics, plots, and data descriptions.
#' @returns The path of the report file
#' @export
#' @examples
#' df <- data.frame(
#'   cases = c(25000, 32000),
#'   deaths = c(13000, 12000),
#'   population = c(100000, 100000)
#' )
#'
#' disease_report <- generate_report(df, title = "Analysis Report",
#'                                     author = "Jane Doe",
#'                                     output_file = "disease_report.html")


generate_report <- function(df, title = "Infectious Disease Analysis Report",
                            author = NULL, columns = NULL,
                            include_metrics = TRUE, sections = NULL,
                            output_file = "report.html") {

  # Check input is a nonempty data frame
  if (!is.data.frame(df) || nrow(df) == 0)
  {
    stop("Input must be a nonempty data frame")
  }

  # Check that the text parameters are text
  text_inputs <- list(title = title, author = author,
                      output_file = output_file)

  for (input in names(text_inputs))
  {
    value <- text_inputs[[input]]

    if (!is.null(value))
    {
      if (!is.character(value) || length(value) != 1 || anyNA(value) ||
          !nzchar(trimws(value)))
      {
        stop(input, " must be a nonempty character string")
      }
    }
  }

  # Check that title and output file name are given
  if (is.null(title))
  {
    stop("Must provide report title")
  }

  if (is.null(output_file))
  {
    stop("Must provide report file name")
  }

  # Check that include_metrics is a logical data type
  if (!is.logical(include_metrics) || length(include_metrics) != 1 ||
      anyNA(include_metrics))
  {
    stop("include_metrics must be TRUE or FALSE")
  }

  # Check that file name has .html extension
  if (!grepl("\\.html$", output_file, ignore.case = TRUE))
  {
    stop("Output file must have an .html extension")
  }

  # Validate the custom sections
  if (!is.null(sections))
  {
    # Check that sections is a list
    if (!is.list(sections))
    {
      stop("Sections must be a list of report sections")
    }

    # Iterate through every section and store validated sections
    sections <- lapply(sections, function(section)
    {

      # Check that section has necessary components (in the event that the user
      # did not use create_section)
      if (!is.list(section) || !identical(names(section),
                                          c("heading", "plot", "text")))
      {
        stop("Each section must have a heading, plot, and text component")
      }

      # Call create_section to perform validation on heading, plot, and text
      create_section(heading = section$heading, plot = section$plot,
                     text = section$text)
    })
  }

  # Calculate statistics
  metrics <- NULL

  if (include_metrics)
  {
    metrics <- calculate_metrics(df, columns = columns)
  }

  # Check if Pandoc is available
  if (!rmarkdown::pandoc_available())
  {
    stop("Pandoc is required to generate HTML reports")
  }

  # Get the output directory
  output_dir <- dirname(path.expand(output_file))

  # Check if directory exists
  if (!dir.exists(output_dir))
  {
    stop("Output directory does not exist")
  }

  # Convert into valid file path
  output_dir <- normalizePath(output_dir, mustWork = TRUE)

  # Create a temporary directory for report generation
  temp_dir <- tempfile("temp_dir")
  dir.create(temp_dir)

  # Remove temporary files when the function finishes
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  # Create a temporary R Markdown file
  rmd_file <- file.path(temp_dir, "report.Rmd")

  # Construct the R Markdown document
  report_content <- c(
    "---",
    "output: html_document",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE)",
    "```",
    "",
    "```{r report-title, results='asis'}",
    "cat('# ', title, '\\n\\n', sep = '')",
    "if (!is.null(author)) {",
    "  cat('**Author:** ', author, '\\n\\n', sep = '')",
    "}",
    "cat('**Date:** ', as.character(Sys.Date()), '\\n\\n', sep = '')",
    "```",
    "",
    "```{r disease-statistics, results='asis'}",
    "if (include_metrics) {",
    "  cat('## Disease Statistics\\n\\n')",
    "  print(knitr::kable(metrics, digits = 2, row.names = FALSE))",
    "  cat('\\n\\n')",
    "}",
    "```",
    "",
    "```{r custom-sections, results='asis', fig.width=8, fig.height=5}",
    "if (!is.null(sections)) {",
    "  for (section in sections) {",
    "",
    "    cat('\\n\\n## ', section$heading, '\\n\\n', sep = '')",
    "",
    "    if (!is.null(section$plot)) {",
    "      for (p in section$plot) {",
    "        print(p)",
    "        cat('\\n\\n')",
    "      }",
    "    }",
    "",
    "    if (!is.null(section$text)) {",
    "      cat(section$text, '\\n\\n')",
    "    }",
    "  }",
    "}",
    "```"
  )

  # Write the R Markdown document
  writeLines(report_content, rmd_file)

  # Create an environment containing the report components
  report_env <- new.env(parent = baseenv())

  report_env$title <- title
  report_env$author <- author
  report_env$include_metrics <- include_metrics
  report_env$metrics <- metrics
  report_env$sections <- sections

  # Render the self-contained HTML report
  report_path <- rmarkdown::render(input = rmd_file,
                                   output_format =
                                     rmarkdown::html_document(self_contained = TRUE),
                                   output_file = basename(output_file),
                                   output_dir = output_dir,
                                   envir = report_env, quiet = TRUE)

  # Return the path of the generated report
  return(report_path)
}
