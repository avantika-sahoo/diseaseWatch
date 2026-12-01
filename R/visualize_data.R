#' @name visualize_data
#' @title Visualize given data
#' @param df A nonempty data frame
#' @param type Character string for the type of visualization graph
#' @param x Character string for column to visualize on x-axis
#' @param y Character string for column to visualize on y-axis
#'   (needed for bar graphs and scatter plots)
#' @description  This function visualizes data of the user's choice, including
#'   histograms, box plots, scatter plots, bar graphs, and choropleth maps. This
#'   function defaults to using a histogram. Missing values in the dataset are
#'   not included in the visualizations.
#' @returns A ggplot2 object
#' @importFrom ggplot2 ggplot aes geom_histogram geom_boxplot geom_point
#'   geom_col
#' @importFrom rlang .data
#' @export
#' @examples
#' df <- data.frame(
#'   cases = c(25, 32),
#'   deaths = c(13000, 12000),
#'   population = c(100000, 100000)
#' )
#'
#' visualize_data(df, type = "histogram", x = "cases")

visualize_data <- function(df, type = "histogram", x = NULL, y = NULL) {

  # Check that the input is a nonempty data frame
  if (!is.data.frame(df) || nrow(df) == 0) {

    stop("Input must be a nonempty data frame")

  }

  # Supported visualization types
  supported_types <- c("histogram", "box", "scatter", "bar", "choropleth")

  # Check that the visualization type is supported,
  # only one visualization type is chosen,
  # and that input is a character string
  if (!is.character(type) || length(type) != 1 || !type %in% supported_types) {

    stop("Unsupported visualization type")

  }

  # Check that a column name is provided
  if (!is.character(x) || length(x) != 1 || anyNA(x)) {

    stop("x must be specified as a single character name")

  }

  # Check that the selected column exists
  if (!x %in% names(df)) {

    stop("Selected column does not exist")

  }

  # Check that selected column is numeric for plots requiring a numeric x
  if (type %in% c("histogram", "box", "scatter")) {

    if (!is.numeric(df[[x]])) {

      stop("Selected column must be numeric")

    }

  }

  # Check if y is valid for plots requiring a second category
  if (type %in% c("scatter", "bar")) {

    if (!is.character(y) || length(y) != 1 || anyNA(y)) {

      stop("y must be specified as a single character name")

    }

    if (!y %in% names(df)) {

      stop("Selected y column does not exist")

    }

    if (!is.numeric(df[[y]])) {

      stop("Selected y column must be numeric")

    }

  }

  # Create histogram
  if (type == "histogram") {

    plot <- ggplot(df, aes(x = .data[[x]])) + geom_histogram(bins = 30, na.rm = TRUE)

  }

  # Create box plot
  if (type == "box") {

    plot <- ggplot(df, aes(x = .data[[x]])) + geom_boxplot(na.rm = TRUE)

  }

  # Create scatter plot
  if (type == "scatter") {

    plot <- ggplot(df, aes(x = .data[[x]], y = .data[[y]])) + geom_point(na.rm = TRUE)

  }

  # Create bar graph
  if (type == "bar") {

    # Column must be either a character or a factor
    if (!(is.character(df[[x]]) || is.factor(df[[x]]))) {

      stop("Selected x column must be a character or a factor")

    }

    plot <- ggplot(df, aes(x = .data[[x]], y = .data[[y]])) + geom_col(na.rm = TRUE)

  }

  # Create choropleth


  return(plot)

}
