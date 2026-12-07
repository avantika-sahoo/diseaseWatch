# Functions for validating user inputs

# Check that input is a nonempty data frame
validate_dataframe <- function(df) {

  if (!is.data.frame(df) || nrow(df) == 0) {

    stop("Input must be a nonempty data frame")

  }

}

# Check character string inputs
validate_string <- function(value, name, allow_null = FALSE, allow_empty = FALSE) {

  # If input is NULL and NULL is permitted, pass validation
  if (is.null(value) && allow_null) {

    return(invisible(NULL))

  }

  # If input is not valid for string inputs, proceed with validation
  if (!is.character(value) || length(value) != 1 || anyNA(value) ||
      (!allow_empty && !nzchar(trimws(value)))) {

    # If input can be empty
    if (allow_empty) {

      stop(name, " must be a single character string")

    }
    else {

      stop(name, " must be a nonempty character string")

    }
  }
}
