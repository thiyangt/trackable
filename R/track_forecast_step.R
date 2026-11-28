#' Forecast Animal Locations Using Step Length and Turning Angle
#'
#' Forecasts animal locations using recent movement step lengths
#' and turning angles. Forecasts are generated independently
#' for each tracking unit.
#'
#' @param .data A `trackable` object containing movement observations
#'   for one or more tracking units.
#' @param n Number of most recent observations to use for estimating
#'   movement characteristics. Defaults to 5.
#' @param horizon A positive integer specifying the number of hourly
#'   forecasting steps. Forecasts are generated from 1 hour up to
#'   `horizon`. Defaults to 1.
#'
#' @return A tibble containing the tracking unit identifier (if
#'   available), forecast timestamps, predicted coordinates,
#'   and forecast horizon. Original variable names and coordinate
#'   units are retained.
#'
#' @details
#' For each tracking unit, the function uses the most recent
#' `n` observations to estimate movement characteristics.
#'
#' Step lengths are calculated as Euclidean distances between
#' consecutive observations. Bearings are calculated using:
#'
#' \deqn{
#' \theta_i = \mathrm{atan2}(\Delta y_i, \Delta x_i).
#' }
#'
#' Turning angles are calculated as the differences between
#' consecutive bearings, adjusted to the interval
#' \eqn{[-\pi, \pi]}.
#'
#' The circular mean turning angle is estimated using:
#'
#' \deqn{
#' \bar{\theta} =
#' \mathrm{atan2}(
#' \mathrm{mean}(\sin(\alpha_i)),
#' \mathrm{mean}(\cos(\alpha_i))
#' ).
#' }
#'
#' The mean movement rate is estimated by dividing each step
#' length by its corresponding observation interval and
#' calculating the arithmetic mean of the resulting rates.
#'
#' For each forecast horizon, the mean turning angle is added
#' to the most recent bearing. The predicted displacement is
#' calculated using the estimated movement rate and forecast
#' horizon.
#'
#' All spatial calculations are performed internally in metres
#' using a local Azimuthal Equidistant (AEQD) projection.
#' This supports both longitude/latitude and projected CRSs.
#' Predicted coordinates are transformed back to the original
#' CRS before returning the forecasts.
#'
#' The tracking identifier, time variable and coordinate
#' variables are automatically identified using the metadata
#' stored in the `trackable` object.
#'
#' When a tracking identifier is available, forecasts are
#' generated independently for each tracking unit. Otherwise,
#' all observations are treated as belonging to one tracking unit.
#'
#' @seealso
#' [track_forecast_baseline()],
#' [track_forecast_smooth()],
#' [track_forecast_step_locationmatch()],
#' [track_forecast_rolling()]
#'
#' @examples
#' \dontrun{
#' # Forecast the next three hours for all elephants
#' track_forecast_step(
#'   trk_ele,
#'   n = 5,
#'   horizon = 3
#' )
#' }
#'
#' @export
track_forecast_step <- function(
    .data,
    n = 5,
    horizon = 1
) {
  
  # Check trackable object
  if (!inherits(.data, "trackable")) {
    stop("`.data` must be a trackable object.", call. = FALSE)
  }
  
  # Validate parameters
  if (length(horizon) != 1 || !is.numeric(horizon) ||
      is.na(horizon) || !is.finite(horizon) ||
      horizon < 1 || horizon != as.integer(horizon)) {
    stop(
      "`horizon` must be a positive integer.",
      call. = FALSE
    )
  }
  
  if (length(n) != 1 || !is.numeric(n) ||
      is.na(n) || !is.finite(n) ||
      n < 3 || n != as.integer(n)) {
    stop(
      "`n` must be an integer greater than or equal to 3.",
      call. = FALSE
    )
  }
  
  # Extract trackable metadata
  id <- attr(.data, "trackable_key")
  time <- attr(.data, "trackable_time")
  coords <- attr(.data, "trackable_coords")
  
  if (is.null(time) || is.null(coords)) {
    stop(
      "The trackable object must contain time and coordinate metadata.",
      call. = FALSE
    )
  }
  
  x <- coords[["x"]]
  y <- coords[["y"]]
  
  if (is.null(x) || is.null(y)) {
    stop(
      "The trackable object must contain x and y coordinate metadata.",
      call. = FALSE
    )
  }
  
  if (length(time) != 1 || length(x) != 1 ||
      length(y) != 1 ||
      (!is.null(id) && length(id) != 1)) {
    stop("Invalid tracking metadata.", call. = FALSE)
  }
  
  required <- c(id, time, x, y)
  
  if (anyNA(required) || any(!required %in% names(.data))) {
    stop(
      "One or more variables specified in the trackable metadata ",
      "are missing from `.data`.",
      call. = FALSE
    )
  }
  
  if (anyDuplicated(required)) {
    stop(
      "The identifier, time and coordinate variables must be distinct.",
      call. = FALSE
    )
  }
  
  # Extract CRS
  original_crs <- sf::st_crs(.data)
  
  if (is.na(original_crs)) {
    stop(
      "The trackable object must have a defined CRS.",
      call. = FALSE
    )
  }
  
  # Validate time
  if (!inherits(.data[[time]], "POSIXct") ||
      anyNA(.data[[time]])) {
    stop(
      "The time variable must be a non-missing POSIXct datetime.",
      call. = FALSE
    )
  }
  
  # Validate coordinates
  if (!is.numeric(.data[[x]]) ||
      !is.numeric(.data[[y]]) ||
      anyNA(.data[[x]]) ||
      anyNA(.data[[y]]) ||
      any(!is.finite(.data[[x]])) ||
      any(!is.finite(.data[[y]]))) {
    stop(
      "Coordinate variables must contain finite numeric values.",
      call. = FALSE
    )
  }
  
  if (!is.null(id) && anyNA(.data[[id]])) {
    stop(
      "Missing tracking identifiers are not allowed.",
      call. = FALSE
    )
  }
  
  # Retain required variables without geometry
  data <- sf::st_drop_geometry(.data) |>
    dplyr::select(dplyr::all_of(required))
  
  # Construct spatial points
  points <- sf::st_as_sf(
    data,
    coords = c(x, y),
    crs = original_crs,
    remove = FALSE
  )
  
  # Transform to longitude/latitude
  points_ll <- sf::st_transform(points, 4326)
  
  ll_coords <- sf::st_coordinates(points_ll)
  
  # Determine local projection centre
  centre_lon <- mean(ll_coords[, 1])
  centre_lat <- mean(ll_coords[, 2])
  
  # Local metric CRS
  metric_crs <- sf::st_crs(
    paste0(
      "+proj=aeqd",
      " +lat_0=", centre_lat,
      " +lon_0=", centre_lon,
      " +datum=WGS84",
      " +units=m",
      " +no_defs"
    )
  )
  
  # Transform coordinates to metres
  metric_points <- sf::st_transform(
    points,
    metric_crs
  )
  
  metric_coords <- sf::st_coordinates(metric_points)
  
  data$.metric_x <- metric_coords[, 1]
  data$.metric_y <- metric_coords[, 2]
  
  # Split by tracking identifier
  animals <- if (is.null(id)) {
    list(data)
  } else {
    split(data, data[[id]], drop = TRUE)
  }
  
  # Forecast independently for each animal
  results <- lapply(animals, function(animal_data) {
    
    # Arrange observations chronologically
    animal_data <- animal_data[
      order(animal_data[[time]]),
      ,
      drop = FALSE
    ]
    
    # Remove duplicate timestamps
    animal_data <- animal_data[
      !duplicated(animal_data[[time]]),
      ,
      drop = FALSE
    ]
    
    # Use the most recent n observations
    animal_data <- utils::tail(animal_data, n)
    
    if (nrow(animal_data) < 3) {
      return(NULL)
    }
    
    # Calculate time differences in hours
    dt <- as.numeric(
      difftime(
        animal_data[[time]][-1],
        animal_data[[time]][-nrow(animal_data)],
        units = "hours"
      )
    )
    
    if (any(!is.finite(dt)) || any(dt <= 0)) {
      return(NULL)
    }
    
    # Calculate movement displacements in metres
    dx <- diff(animal_data$.metric_x)
    dy <- diff(animal_data$.metric_y)
    
    # Step lengths
    step_length <- sqrt(dx^2 + dy^2)
    
    # Bearings
    bearing <- atan2(dy, dx)
    
    # Turning angles
    turning <- atan2(
      sin(diff(bearing)),
      cos(diff(bearing))
    )
    
    # Circular mean turning angle
    mean_turn <- atan2(
      mean(sin(turning)),
      mean(cos(turning))
    )
    
    if (!is.finite(mean_turn)) {
      return(NULL)
    }
    
    # Mean movement rate in metres per hour
    mean_step_rate <- mean(step_length / dt)
    
    # Last observed direction
    last_bearing <- tail(bearing, 1)
    
    # Latest observed location
    last <- animal_data[nrow(animal_data), , drop = FALSE]
    
    current_x <- last$.metric_x
    current_y <- last$.metric_y
    current_time <- last[[time]]
    
    # Generate forecasts for each hourly horizon
    forecasts <- lapply(seq_len(as.integer(horizon)), function(h) {
      
      # Forecast direction
      forecast_bearing <- last_bearing + h * mean_turn
      
      # Forecast displacement in metres
      distance <- mean_step_rate * h
      
      predicted_x <- current_x +
        distance * cos(forecast_bearing)
      
      predicted_y <- current_y +
        distance * sin(forecast_bearing)
      
      # Transform forecast back to original CRS
      predicted_point <- sf::st_sfc(
        sf::st_point(c(predicted_x, predicted_y)),
        crs = metric_crs
      )
      
      predicted_original <- sf::st_transform(
        predicted_point,
        original_crs
      )
      
      predicted_coords <- sf::st_coordinates(
        predicted_original
      )
      
      # Construct forecast row
      forecast <- last
      
      forecast[[time]] <- current_time + h * 3600
      forecast[[x]] <- predicted_coords[1, 1]
      forecast[[y]] <- predicted_coords[1, 2]
      
      forecast$.metric_x <- NULL
      forecast$.metric_y <- NULL
      
      forecast$horizon <- h
      
      forecast
    })
    
    dplyr::bind_rows(forecasts)
  })
  
  # Remove tracking units without sufficient observations
  results <- Filter(Negate(is.null), results)
  
  if (length(results) == 0) {
    
    output <- tibble::as_tibble(
      data[0, required, drop = FALSE]
    )
    
    output$horizon <- integer()
    
    return(output)
  }
  
  # Combine forecasts
  dplyr::bind_rows(results)
}
