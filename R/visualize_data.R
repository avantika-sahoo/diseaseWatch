#' @name visualize_data
#' @title Visualize given data
#' @param df A nonempty data frame
#' @param type Character string for the type of visualization graph. Supported
#'   types are "histogram", "box", "scatter", "bar", and "choropleth". Default
#'   type is "histogram".
#' @param x Character string for column to visualize on x-axis. For choropleth
#'   map, specifies which column contains country names.
#' @param y Character string for column to visualize on y-axis
#'   (needed for bar graphs and scatter plots)
#' @param title Character string for the plot title
#' @param x_label Character string for the x-axis label
#' @param y_label Character string for the y-axis label
#' @description  This function visualizes data of the user's choice, including
#'   histograms, box plots, scatter plots, bar graphs, and choropleth maps.
#'   Missing values in the dataset are not included in the visualizations.
#' @returns A ggplot2 object
#' @importFrom ggplot2 ggplot aes geom_histogram geom_boxplot geom_point
#'   geom_col geom_sf labs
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
#'
#'   map_df <- data.frame(country = c("USA", "India", "France"),
#'   cases = c(100, 200, 300))
#'
#' visualize_data(map_df, type = "choropleth", x = "country", y = "cases")

visualize_data <- function(df, type = "histogram", x = NULL, y = NULL,
                           title = NULL, x_label = NULL, y_label = NULL) {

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
  if (type %in% c("scatter", "bar", "choropleth")) {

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

  # Check if plot labels are single text variables
  labels <- list(title = title, x_label = x_label, y_label = y_label)

  for (label in names(labels)) {

    value <- labels[[label]]

    if (!is.null(value)) {

      if (!is.character(value) || length(value) != 1 || anyNA(value)) {

        stop(label, " must be a single character string")

      }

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

  # Create choropleth map
  if (type == "choropleth") {

    # Column must be either a character or a factor
    if (!(is.character(df[[x]]) || is.factor(df[[x]]))) {

      stop("Selected x column must contain country names")

    }

    # Additional country code mappings
    custom_codes <- c(
      "Micronesia" = "FSM",
      "CAR" = "CAF",
      "Saint Martin" = "MAF",
      "St. Barth" = "BLM"
    )

    # Convert country names to ISO country codes
    country_codes <- countrycode::countrycode(
      as.character(df[[x]]),
      origin = "country.name",
      destination = "iso3c",
      custom_match = custom_codes,
      warn = FALSE
    )

    # Get world geographic boundaries
    world <- rnaturalearth::ne_countries(
      scale = "medium",
      type = "map_units",
      returnclass = "sf"
    )

    # Identify entries with matching geographic boundaries
    matched <- !is.na(country_codes) & country_codes %in% world$iso_a3_eh

    # If no countries could be matched, inform the user and halt program
    if (!any(matched)) {

      stop("No countries could be matched to geographic boundaries")

    }

    # Inform the user about unmatched entries
    if (any(!matched)) {

      warning("Unmatched geographic entries: ",
              paste(unique(df[[x]][!matched]), collapse = ", "))

    }

    # Create a data frame for geographic data
    map_data <- data.frame(
      iso3c = country_codes[matched],
      value = df[[y]][matched]
    )

    # Check for duplicate country codes
    if (anyDuplicated(map_data$iso3c) > 0) {

      stop("Duplicate country codes found in selected data")

    }

    # Join geographic and numerical data
    world_joined <- merge(
      world,
      map_data,
      by.x = "iso_a3_eh",
      by.y = "iso3c",
      all.x = TRUE
    )

    # Create choropleth map
    plot <- ggplot(world_joined) + geom_sf(aes(fill = .data[["value"]])) +
      labs(fill = y)

  }

  # Add plot title
  if (!is.null(title)) {

    plot <- plot + labs(title = title)

  }

  # Add x-axis and y-axis labels
  if (type != "choropleth") {

    if (!is.null(x_label)) {

      plot <- plot + labs(x = x_label)

    }

    if (!is.null(y_label)) {

      plot <- plot + labs(y = y_label)

    }

  }

  return(plot)

}
