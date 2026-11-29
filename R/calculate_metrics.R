#' @name calculate_metrics
#' @title Calculate metrics of data
#' @param df A data frame
#' @param columns Optional character vector specifying which numeric columns
#'   to analyze. If NULL, all numeric columns are chosen.
#' @description  This function calculates metrics for numeric columns, including
#'   the mean, median, minimum, maximum, standard deviation, and variance.
#' @returns A data frame containing the statistics of numeric columns.
#' @importFrom stats median sd var
#' @export
#' @examples
#' df <- data.frame(
#'   cases = c(25, 32),
#'   deaths = c(13000, 12000),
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

    # Remove missing values
    values <- df[[col]]
    values <- values[!is.na(values)]

    if (length(values) == 0) {
      return(data.frame(
        variable = col,
        total = NA_real_,
        mean = NA_real_,
        median = NA_real_,
        min = NA_real_,
        max = NA_real_,
        sd = NA_real_,
        variance = NA_real_
      ))
    }

    # Calculate metrics
    data.frame(
      variable = col,
      total = sum(values),
      mean = mean(values),
      median = median(values),
      min = min(values),
      max = max(values),
      sd = sd(values),
      variance = var(values)
    )

  })

  # Combine results into a single data frame
  metrics <- do.call(rbind, metrics)

  return(metrics)

}
