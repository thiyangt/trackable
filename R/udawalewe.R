#' Simulated Elephant Tracking Data from Udawalawe
#'
#' A dataset containing simulated GPS tracking observations of elephants
#' in the Udawalawe region of Sri Lanka. Each row represents the recorded
#' geographic location of an elephant at a specific timestamp.
#'
#' The dataset contains multiple elephant trajectories recorded at hourly
#' intervals throughout 2025. It can be used to demonstrate animal movement
#' analysis, trajectory visualisation, home-range estimation, and
#' spatio-temporal analysis using the `trackable` package.
#'
#' @format A tibble with observations of elephant movements and 4 variables:
#' \describe{
#'   \item{elephant}{Character. Unique identifier for each elephant.}
#'   \item{datetime}{POSIXct. Date and time of the GPS observation.}
#'   \item{lon}{Double. Longitude of the recorded GPS location.}
#'   \item{lat}{Double. Latitude of the recorded GPS location.}
#' }
#'
#' @details
#' The dataset is simulated and does not represent the actual GPS locations
#' of wild elephants. It is intended for reproducible examples and
#' demonstrations of animal tracking methods.
#'
#' @source Simulated data based on geographic and movement characteristics
#' of the Udawalawe region, Sri Lanka.
#'
#' @seealso [trackable()] for creating animal tracking objects.
#'
#' @examples
#' data(udawalewe)
#'
#' library(dplyr)
#'
#' udawalewe |>
#'   group_by(elephant) |>
#'   summarise(n_observations = n())
#'
#' @keywords datasets
"udawalewe"