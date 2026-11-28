#' Forecast Locations Using Weighted Movement Velocities
#'
#' Forecasts animal locations using weighted averages of recent
#' movement velocities. More recent movements receive higher weights.
#' Forecasts are generated independently for each tracking unit
#' at each hourly forecasting step up to the specified horizon.
#'
#' @param .data A `trackable` object containing movement observations
#'   for one or more tracking units.
#' @param n An integer specifying the number of most recent
#'   observations used to estimate movement velocities. Defaults to 5.
#' @param horizon A positive integer specifying the number of hourly
#'   forecasting steps. Forecasts are generated from 1 hour up to
#'   `horizon` hours ahead. Defaults to 3.
#' @param decay A numeric value controlling the rate at which weights
#'   decrease for older movement velocities. Must be greater than
#'   0 and at most 1. Defaults to 0.7.
#'
#' @return A tibble containing the tracking unit identifier (if
#'   available), forecast timestamps, and predicted coordinates.
#'   The original variable names specified in the `trackable`
#'   metadata are retained. One forecast is returned for each
#'   tracking unit and hourly forecasting step.
#'
#' @details
#' The function estimates movement velocities from the most recent
#' `n` observations available for each tracking unit. The time
#' interval between consecutive observations is taken into account
#' when calculating movement velocities.
#'
#' A weighted average of the estimated x- and y-direction velocities
#' is calculated, assigning greater weights to more recent movements.
#' Exponential decay weights are calculated as:
#'
#' \deqn{
#' w_i = \frac{\lambda^{m-i}}
#' {\sum_{j=1}^{m}\lambda^{m-j}}
#' }
#'
#' where \eqn{\lambda} is the decay parameter and \eqn{m=n-1}
#' is the number of movement velocities.
#'
#' The predicted locations are obtained by extrapolating the latest
#' observed location using the weighted average velocities. Forecasts
#' are generated at each hourly step from 1 up to `horizon`.
#'
#' The tracking unit identifier, time variable, and coordinate
#' variables are automatically identified using the metadata
#' stored in the `trackable` object.
#'
#' When a tracking identifier is available, observations are
#' processed independently for each identifier value. If no
#' tracking identifier is available, observations are treated
#' as belonging to a single tracking unit.
#'
#' Duplicate timestamps are removed independently within each
#' tracking unit before estimating movement velocities.
#' Tracking units with fewer than `n` unique observations
#' are excluded from the forecasts.
#'
#' @seealso
#' [track_forecast_baseline()],
#' [track_forecast_rolling()],
#' [track_forecast_regression_locationmatch()]
#'
#' @examples
#' # Forecast the next three hours
#' # track_forecast_smooth(trk_ele, n = 5, horizon = 3)
#'
#' # Forecast the next five hours
#' # track_forecast_smooth(trk_ele, n = 5, horizon = 5)
#'
#' @export
track_forecast_smooth <- function(
    .data,
    n = 5,
    horizon = 3,
    decay = 0.7
) {
  
  # Check trackable object
  if (!inherits(.data, "trackable")) {
    stop("`.data` must be a trackable object.", call. = FALSE)
  }
  
  # Validate parameters
  if (length(n) != 1 || !is.numeric(n) ||
      is.na(n) || !is.finite(n) ||
      n < 2 || n != as.integer(n)) {
    stop(
      "`n` must be an integer greater than or equal to 2.",
      call. = FALSE
    )
  }
  
  if (length(horizon) != 1 || !is.numeric(horizon) ||
      is.na(horizon) || !is.finite(horizon) ||
      horizon < 1 || horizon != as.integer(horizon)) {
    stop(
      "`horizon` must be a positive integer.",
      call. = FALSE
    )
  }
  
  if (length(decay) != 1 || !is.numeric(decay) ||
      is.na(decay) || !is.finite(decay) ||
      decay <= 0 || decay > 1) {
    stop(
      "`decay` must be greater than 0 and at most 1.",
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
  
  # Validate metadata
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
      "The identifier, time, and coordinate variables must be distinct.",
      call. = FALSE
    )
  }
  
  # Validate datetime
  if (!inherits(.data[[time]], "POSIXct")) {
    stop(
      "The time variable must be a POSIXct datetime variable.",
      call. = FALSE
    )
  }
  
  # Validate coordinates
  if (!is.numeric(.data[[x]]) || !is.numeric(.data[[y]]) ||
      anyNA(.data[[x]]) || anyNA(.data[[y]]) ||
      any(!is.finite(.data[[x]])) ||
      any(!is.finite(.data[[y]]))) {
    stop(
      "Coordinate variables must contain finite numeric values.",
      call. = FALSE
    )
  }
  
  # Validate time and identifier
  if (anyNA(.data[[time]]) ||
      (!is.null(id) && anyNA(.data[[id]]))) {
    stop(
      "Missing values are not allowed in tracking variables.",
      call. = FALSE
    )
  }
  
  # Retain required variables
  data <- .data |>
    dplyr::select(dplyr::all_of(required))
  
  # Split observations by tracking identifier
  animals <- if (is.null(id)) {
    list(data)
  } else {
    split(data, data[[id]], drop = TRUE)
  }
  
  # Forecast independently for each tracking unit
  results <- lapply(animals, function(animal_data) {
    
    # Arrange observations chronologically and remove duplicate times
    animal_data <- animal_data |>
      dplyr::arrange(.data[[time]]) |>
      dplyr::distinct(.data[[time]], .keep_all = TRUE)
    
    # Check number of observations
    if (nrow(animal_data) < n) {
      return(NULL)
    }
    
    # Select most recent observations
    animal_data <- animal_data |>
      dplyr::slice_tail(n = n)
    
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
    
    # Calculate movement velocities
    vx <- diff(animal_data[[x]]) / dt
    vy <- diff(animal_data[[y]]) / dt
    
    # Calculate exponential decay weights
    m <- length(vx)
    
    weights <- decay ^ rev(seq_len(m) - 1)
    weights <- weights / sum(weights)
    
    # Weighted average velocities
    vx_hat <- sum(weights * vx)
    vy_hat <- sum(weights * vy)
    
    # Latest observed location
    last <- animal_data[nrow(animal_data), , drop = FALSE]
    
    # Generate forecasts for each hourly horizon
    forecasts <- lapply(seq_len(as.integer(horizon)), function(h) {
      
      forecast <- last
      
      forecast[[time]] <- last[[time]] + h * 3600
      forecast[[x]] <- last[[x]] + vx_hat * h
      forecast[[y]] <- last[[y]] + vy_hat * h
      
      forecast
    })
    
    dplyr::bind_rows(forecasts)
  })
  
  # Combine forecasts
  results <- Filter(Negate(is.null), results)
  
  if (length(results) == 0) {
    return(tibble::as_tibble(
      data[0, , drop = FALSE]
    ))
  }
  
  dplyr::bind_rows(results)
}
