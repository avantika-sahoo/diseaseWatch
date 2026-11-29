#' @name calculate_metrics
#' @title Calculate metrics of data
#' @param df A data frame
#' @description  This function calculates metrics from the infectious disease
#'   data. Metrics of case counts are calculated, including the mean, median,
#'   minumum, and maximum.
#' @returns Metrics of infectious disease data

#' @examples
#' df <- data.frame(
#'   date = c("2026-08-15", "2026-12-12"),
#'   region = c("Region A", "Region A"),
#'   cases = c(25, 32),
#'   population = c(100000, 100000)
#' )
#'
#' calculate_metrics(df)

calculate_metrics <- function(df, columns = NULL) {

  # Check that the input is a nonempty data frame
  if (!is.data.frame(df) || nrow(df) == 0) {

    stop("Input must be a nonempty data frame")

  }

  # Select all numeric columns if none are specified
  if (is.null(columns)) {

    columns <- names(df)[vapply(df, is.numeric, logical(1))]

  }

  # Check that columns were selected
  if (length(columns) == 0) {

    stop("No columns selected for analysis")

  }

  # Check that the column names are character values
  if (!is.character(columns) || anyNA(columns)) {

    stop("Columns must be specified as character names")

  }

  # Check that the selected columns exist
  if (!all(columns %in% names(df))) {

    stop("One or more selected columns do not exist")

  }

  # Check that all selected columns are numeric
  if (!all(vapply(df[columns], is.numeric, logical(1)))) {

    stop("All selected columns must be numeric")

  }

  # Calculate metrics for each selected column
  metrics <- lapply(columns, function(col) {

    values <- df[[col]]

    data.frame(
      variable = col,
      total = sum(values, na.rm = TRUE),
      mean = mean(values, na.rm = TRUE),
      median = median(values, na.rm = TRUE),
      min = min(values, na.rm = TRUE),
      max = max(values, na.rm = TRUE)
    )

  })

  # Combine results into a single data frame
  metrics <- do.call(rbind, metrics)

  return(metrics)

}
