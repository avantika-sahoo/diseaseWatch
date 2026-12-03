#' @name create_section
#' @title Create a section for the report
#' @param title Character string for the plot title
#' @param plot An optional ggplot object or list of ggplot objects to include
#'   in the section
#' @param text An optional character string for text within a section
#' @description  This function creates a section to include in the generated
#'   report. Sections must include a section heading. Optional additions
#'   to a section include plots and text. The resulting section can be passed
#'   into generate_report()
#' @returns A list containing the section heading, list optional plots, and
#'   optional text
#' @export
#' @examples
#' section1 <- create_section(heading = "Distribution of Cases",
#'                             plot = histogram,
#'                             text = "The distribution of cases is right-skewed.")
#' section2 <- create_section(heading = "Distribution of Cases",
#'                             plot = list(scatter, histogram),
#'                             text = "Both visualizations show skewness")

create_section <- function(heading, plot = NULL, text = NULL) {

  # Check that heading is a nonempty character string
  if (!is.character(heading) || length(heading) != 1 || anyNA(heading) ||
      !nzchar(trimws(heading)))
  {
    stop("Heading must be a nonempty character string")
  }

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
  if (!is.null(text))
  {
    if (!is.character(text) || length(text) != 1 || anyNA(text) ||
        !nzchar(trimws(text)))
    {
      stop("Text must be a nonempty character string")
    }
  }

  # Create the section
  section <- list(heading = heading, plot = plot, text = text)

  return(section)
}
