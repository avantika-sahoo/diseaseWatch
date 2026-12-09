#' @name create_section
#' @title Create a section for the report
#' @param heading Character string for the plot title
#' @param plot An optional ggplot object or list of ggplot objects to include
#'   in the section
#' @param text An optional character string for text within a section
#' @description  This function creates a section to include in the generated
#'   report. Sections must include a section heading. Optional additions
#'   to a section include plots and text. The resulting section can be passed
#'   into generate_report()
#' @returns A list containing the section heading, optional plots, and
#'   optional text
#' @export
#' @examples
#' covid_clean <- prepare_data(covid_worldwide)
#'
#' p_histogram <- visualize_data(
#'   covid_clean,
#'   type = "histogram",
#'   x = "total_cases",
#'   title = "Distribution of Reported COVID-19 Cases",
#'   x_label = "Total Cases",
#'   y_label = "Frequency"
#' )
#'
#' section1 <- create_section(
#'   heading = "Distribution of COVID-19 Cases",
#'   plot = p_histogram,
#'   text = "The distribution of COVID-19 cases is right-skewed."
#' )

create_section <- function(heading, plot = NULL, text = NULL) {

  # Check that heading is a nonempty character string
  validate_string(heading, "Heading")

  # Validate the optional plots
  if (!is.null(plot)) {

    # Convert a single ggplot object into a list
    if (inherits(plot, "ggplot"))
    {
      plot <- list(plot)
    }

    # Verify that all elements are ggplot objects
    if (!is.list(plot) || !all(vapply(plot, inherits, logical(1), "ggplot")))
    {
      stop("Plot must be a ggplot object or a list of ggplot objects")
    }
  }

  # Check that text is a nonempty character string
  validate_string(text, "Text", allow_null = TRUE)

  # Create the section
  section <- list(heading = heading, plot = plot, text = text)

  return(section)
}
