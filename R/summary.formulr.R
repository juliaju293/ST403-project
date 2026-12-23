#' Summarise Formula 1 data
#'
#' Displays a summary of Formula 1 data, including
#' the number of races, drivers, constructors and circuits.
#' Also displays the driver and constructor championship
#' leaders at the last round of each year.
#'
#' @param object An object of class \code{"formulr"}.
#' @param ... Additional arguments.
#'
#' @return Prints a summary to the console and returns
#' \code{NULL} invisibly.
#'
#' @note Championship results are not shown when driver
#' or circuit filters are applied.
#'
#' @export
#' @importFrom dplyr group_by ungroup filter select
#' @importFrom dplyr %>%
#'
#' @examples
#' \dontrun{
#' dat <- load_formulr()
#' summary(dat)
#' }
summary.formulr <- function(object, ...) {

  race_data <- object$race_data

  cat("Formula 1 Data Summary\n")
  cat("----------------------\n")

  cat("Years:", attr(object, "start_year"), "-",
      attr(object, "end_year"), "\n")

  cat("Number of races:",
      nrow(unique(race_data[, c("year", "round")])), "\n")

  cat("Number of drivers:",
      length(unique(race_data$driver_name)), "\n")

  cat("Number of constructors:",
      length(unique(race_data$constructor_name)), "\n")

  cat("Number of circuits:",
      length(unique(race_data$circuit_name)), "\n")

  if (is.null(attr(object, "driver")) &
      is.null(attr(object, "circuit"))) {

    driver_winners <- object$driver_standings_data %>%
      group_by(year) %>%
      filter(round == max(round)) %>%
      filter(championship_position == 1) %>%
      ungroup() %>%
      select(year, driver_name, championship_points)

    constructor_winners <- object$constructor_standings_data %>%
      group_by(year) %>%
      filter(round == max(round)) %>%
      filter(championship_position == 1) %>%
      ungroup() %>%
      select(year, constructor_name, championship_points)

    cat("\nDriver Championship Leaders\n")
    cat("---------------------------\n")
    print(as.data.frame(driver_winners), row.names = FALSE)

    cat("\nConstructor Championship Leaders\n")
    cat("--------------------------------\n")
    print(as.data.frame(constructor_winners), row.names = FALSE)

  } else {

    cat("\nRemove driver and circuit filters to see championship results.\n")

    }

}
