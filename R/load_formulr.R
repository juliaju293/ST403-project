#' Load Formula 1 Race Data from Kaggle
#'
#' Downloads, cleans and combines Formula 1 data.
#' Allows users to filter data by year, driver and circuit.
#'
#' @param start_year The starting year. Defaults to 2021.
#' @param end_year The ending year. Defaults to 2026.
#' @param driver Driver name(s). Defaults to \code{NULL} for all drivers.
#' @param circuit Circuit name(s). Defaults to \code{NULL} for all circuits.
#'
#' @return An object of class \code{"formulr"} containing
#' five data frames: race data, lap data, driver standings,
#' constructor standings and constructor results.
#'
#' @note An internet connection is required to download the data.
#' The driver filter does not affect constructor data.
#' Circuit types are classified using the median number of
#' corners per km across 30 reference circuits.
#' Circuit lengths and corner counts are based on the
#' latest layouts listed on Wikipedia and may differ from
#' historical layouts.
#' The circuit reference dataset is not automatically updated.
#' Circuits not in the reference dataset may have missing values.
#'
#' @export
#' @author Ayesha Butt, Julia Jurek, Ciarabel Rose Hogen
#' @importFrom dplyr filter select rename mutate arrange left_join desc
#' @importFrom dplyr %>%
#' @importFrom utils download.file unzip read.csv
#' @importFrom stats median
#'
#' @references
#' \url{https://www.kaggle.com/datasets/jtrotman/formula-1-race-data}
#'
#' \url{https://en.wikipedia.org/wiki/List_of_Formula_One_circuits}
#'
#' @examples
#' \dontrun{
#' dat <- load_formulr()
#' dat <- load_formulr(driver = "Lewis Hamilton")
#' dat <- load_formulr(circuit = "Silverstone Circuit")
#' }

load_formulr <- function(start_year = 2021, end_year = 2026,
                         driver = NULL, circuit = NULL) {

  if (length(start_year) != 1 | length(end_year) != 1) {
    stop("Enter one start year and one end year")
  }

  if (is.na(start_year) | is.na(end_year)) {
    stop("Years cannot be missing")
  }

  if (!is.numeric(start_year) | !is.numeric(end_year)) {
    stop("Years must be numeric")
  }

  if (!is.finite(start_year) | !is.finite(end_year)) {
    stop("Years must be finite")
  }

  if (start_year != floor(start_year) | end_year != floor(end_year)) {
    stop("Years must be whole numbers")
  }

  if (start_year > end_year) {
    stop("Start year must be less than or equal to end year")
  }

  url <- "https://www.kaggle.com/api/v1/datasets/download/jtrotman/formula-1-race-data"

  zip_file <- tempfile(fileext = ".zip")
  data_folder <- tempfile()

  on.exit(unlink(c(zip_file, data_folder), recursive = TRUE))

  download.file(url, zip_file, mode = "wb")
  dir.create(data_folder)
  unzip(zip_file, exdir = data_folder)

  circuits <- read.csv(file.path(data_folder, "circuits.csv"))
  constructor_results <- read.csv(file.path(data_folder, "constructor_results.csv"))
  constructor_standings <- read.csv(file.path(data_folder, "constructor_standings.csv"))
  constructors <- read.csv(file.path(data_folder, "constructors.csv"))
  driver_standings <- read.csv(file.path(data_folder, "driver_standings.csv"))
  drivers <- read.csv(file.path(data_folder, "drivers.csv"))
  lap_times <- read.csv(file.path(data_folder, "lap_times.csv"))
  qualifying <- read.csv(file.path(data_folder, "qualifying.csv"))
  races <- read.csv(file.path(data_folder, "races.csv"))
  results <- read.csv(file.path(data_folder, "results.csv"))
  status <- read.csv(file.path(data_folder, "status.csv"))

  if (start_year < min(races$year) | end_year > max(races$year)) {
    stop("Selected years are outside the available data range")
  }

  races <- races %>%
    filter(year >= start_year, year <= end_year) %>%
    select(raceId, year, round, circuitId, name, date)

  races$date <- as.Date(races$date)

  races <- races %>%
    arrange(year, round)

  circuits <- circuits %>%
    select(circuitId, name, location, country, alt) %>%
    filter(circuitId %in% races$circuitId)

  circuits <- circuits %>%
    rename(circuit_name = name)

  circuits <- circuits %>%
    rename(altitude = alt)

  #classifying circuits based on corner density
  circuit_layout <- circuit_layout %>%
    mutate(corner_density = number_of_corners / circuit_length)

  circuit_layout <- circuit_layout %>%
    mutate(circuit_type = ifelse(
      corner_density >= median(corner_density),
      "High corner density",
      "Low corner density"))

  circuits <- circuits %>%
    left_join(circuit_layout, by = "circuit_name")

  if (!is.null(circuit)) {
    if (!all(circuit %in% circuits$circuit_name)) {
      stop("Selected circuit not found")
    }

    circuits <- circuits %>%
      filter(circuit_name %in% circuit)

    races <- races %>%
      filter(circuitId %in% circuits$circuitId)
  }

  drivers <- drivers %>%
    mutate(driver_name = paste(forename, surname)) %>%
    select(driverId, driver_name, dob, nationality)

  drivers$dob <- as.Date(drivers$dob)

  constructors <- constructors %>%
    select(constructorId, name, nationality) %>%
    rename(constructor_name = name,
           constructor_nationality = nationality)

  results <- results %>%
    filter(raceId %in% races$raceId)

  results <- results %>%
    select(raceId, driverId, constructorId, grid,
           position, positionText, positionOrder,
           points, laps, fastestLapTime,
           fastestLapSpeed, statusId)

  results[results == "\\N"] <- NA
  results$grid <- as.numeric(results$grid)
  results$position <- as.numeric(results$position)
  results <- results %>%
    select(-fastestLapSpeed) %>%
    rename(starting_position = grid,
           finishing_position = position,
           position_text = positionText,
           position_order = positionOrder,
           fastest_lap_time = fastestLapTime)

  qualifying <- qualifying %>%
    filter(raceId %in% races$raceId)

  qualifying <- qualifying %>%
    select(raceId, driverId, constructorId, position, q1, q2, q3) %>%
    rename(qualifying_position = position)
  qualifying[qualifying == "\\N"] <- NA

  lap_times <- lap_times %>%
    filter(raceId %in% races$raceId)

  lap_times <- lap_times %>%
    mutate(lap_time_seconds = milliseconds / 1000)

  lap_times <- lap_times %>%
    select(raceId, driverId, lap, position, lap_time_seconds) %>%
    rename(lap_position = position)

  driver_standings <- driver_standings %>%
    filter(raceId %in% races$raceId)

  driver_standings <- driver_standings %>%
    select(raceId, driverId, points, position, wins) %>%
    rename(championship_points = points,
           championship_position = position)

  driver_standings[driver_standings == "\\N"] <- NA
  driver_standings$championship_position <-
    as.numeric(driver_standings$championship_position)

  constructor_standings <- constructor_standings %>%
    filter(raceId %in% races$raceId)

  constructor_standings <- constructor_standings %>%
    select(raceId, constructorId, points, position, wins) %>%
    rename(championship_points = points,
           championship_position = position)

  constructor_results <- constructor_results %>%
    filter(raceId %in% races$raceId)

  constructor_results <- constructor_results %>%
    select(raceId, constructorId, points)

  status <- status %>%
    filter(statusId %in% results$statusId)

  drivers <- drivers %>%
    filter(driverId %in% results$driverId |
             driverId %in% lap_times$driverId |
             driverId %in% driver_standings$driverId)
  #combining
  race_data <- results %>%
    left_join(races, by = "raceId") %>%
    left_join(drivers, by = "driverId")
  race_data <- race_data %>%
    left_join(constructors, by = "constructorId")
  race_data <- race_data %>%
    left_join(circuits, by = "circuitId")
  race_data <- race_data %>%
    left_join(status, by = "statusId")
  race_data <- race_data %>%
    left_join(qualifying %>% select(-constructorId),
              by = c("raceId", "driverId"))

  race_data <- race_data %>%
    select(-raceId, -driverId, -constructorId,
           -circuitId, -statusId) %>%
    rename(race_name = name,
           driver_nationality = nationality,
           date_of_birth = dob)

  race_data <- race_data %>%
    select(year, round, race_name, date,
           circuit_name, location, country, altitude,
           circuit_length, number_of_corners,
           corner_density, circuit_type,
           driver_name, date_of_birth, driver_nationality,
           constructor_name, constructor_nationality,
           qualifying_position, q1, q2, q3,
           starting_position, finishing_position,
           position_text, position_order,
           points, laps, fastest_lap_time, status) %>%
    arrange(year, round, position_order)

  lap_data <- lap_times %>%
    left_join(races, by = "raceId") %>%
    left_join(drivers, by = "driverId") %>%
    left_join(circuits, by = "circuitId")
  lap_data <- lap_data %>%
    select(-raceId, -driverId, -circuitId,
           -dob, -nationality) %>%
    rename(race_name = name)
  lap_data <- lap_data %>%
    select(year, round, race_name, date,
           circuit_name, location, country, altitude,
           circuit_length, number_of_corners,
           corner_density, circuit_type,
           driver_name, lap, lap_position, lap_time_seconds) %>%
    arrange(year, round, driver_name, lap)

  driver_standings_data <- driver_standings %>%
    left_join(races, by = "raceId") %>%
    left_join(drivers, by = "driverId")
  driver_standings_data <- driver_standings_data %>%
    select(-raceId, -driverId, -circuitId,
           -dob, -nationality) %>%
    rename(race_name = name)
  driver_standings_data <- driver_standings_data %>%
    select(year, round, race_name, date,
           driver_name, championship_position,
           championship_points, wins) %>%
    arrange(year, round, championship_position)

  constructor_standings_data <- constructor_standings %>%
    left_join(races, by = "raceId") %>%
    left_join(constructors, by = "constructorId")
  constructor_standings_data <- constructor_standings_data %>%
    select(-raceId, -constructorId, -circuitId,
           -constructor_nationality) %>%
    rename(race_name = name)
  constructor_standings_data <- constructor_standings_data %>%
    select(year, round, race_name, date,
           constructor_name, championship_position,
           championship_points, wins) %>%
    arrange(year, round, championship_position)

  constructor_results_data <- constructor_results %>%
    left_join(races, by = "raceId") %>%
    left_join(constructors, by = "constructorId")

  constructor_results_data <- constructor_results_data %>%
    select(-raceId, -constructorId, -circuitId,
           -constructor_nationality) %>%
    rename(race_name = name)

  constructor_results_data <- constructor_results_data %>%
    select(year, round, race_name, date,
           constructor_name, points) %>%
    arrange(year, round, desc(points))

  if (!is.null(driver)) {

    if (!all(driver %in% drivers$driver_name)) {
      stop("Selected driver not found")
    }

    race_data <- race_data %>%
      filter(driver_name %in% driver)

    lap_data <- lap_data %>%
      filter(driver_name %in% driver)

    driver_standings_data <- driver_standings_data %>%
      filter(driver_name %in% driver)
  }

  output <- list(
    race_data = race_data,
    lap_data = lap_data,
    driver_standings_data = driver_standings_data,
    constructor_standings_data = constructor_standings_data,
    constructor_results_data = constructor_results_data
  )

  class(output) <- c("formulr", "listof")
  attr(output, "source") <- url
  attr(output, "start_year") <- start_year
  attr(output, "end_year") <- end_year
  attr(output, "driver") <- driver
  attr(output, "circuit") <- circuit
  return(output)

}

