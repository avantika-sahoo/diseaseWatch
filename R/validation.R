# Functions for validating user inputs

# Check that input is a nonempty data frame
validate_dataframe <- function(df) {

  if (!is.data.frame(df) || nrow(df) == 0) {

    stop("Input must be a nonempty data frame")

  }

}
