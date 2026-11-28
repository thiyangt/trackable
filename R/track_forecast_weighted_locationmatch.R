#' Forecast Animal Locations Using Similar Historical Locations
#'
#' Forecasts animal locations by identifying historical observations
#' spatially close to the latest recorded location. Subsequent
#' movements from these historical observations are combined using
#' distance-based exponential weights.
#'
#' Forecasts are generated independently for each tracking unit
#' and each hourly forecasting step.
#'
#' @param .data A `trackable` object containing movement observations
#'   for one or more tracking units.
#' @param horizon A positive integer specifying the number of hourly
#'   forecasting steps. Forecasts are generated from 1 hour up to
#'   `horizon`. Defaults to 1.
#' @param radius Spatial search radius in metres. Defaults to 100.
#' @param lookback Historical search window in hours. Defaults to `Inf`,
#'   which considers all available historical observations.
#' @param decay Positive parameter controlling the rate at which
#'   spatial weights decrease with distance. Defaults to 0.5.
#' @param tolerance Maximum acceptable difference, in hours, between
#'   the target forecast time and the nearest subsequent observation.
#'   Defaults to 0.5.
#'
#' @return A tibble containing the tracking unit identifier (if
#'   available), forecast timestamps, predicted coordinates,
#'   forecast horizon, number of historical matches, and search
#'   radius used. Original variable names and coordinate units
#'   are retained.
#'
#' @details
#' For each tracking unit, the latest recorded location is used
#' as the reference location.
#'
#' Historical observations are selected based on their spatial
#' proximity to the latest location and their occurrence within
#' the specified lookback period.
#'
#' For each historical observation at time \(t_i\), the function
#' identifies the nearest subsequent observation to
#' \(t_i+h\), where \(h\) is the forecast horizon. Only observations
#' occurring before or at the latest recorded time are considered.
#'
#' Spatial distances and displacement calculations are performed
#' internally in metres using a local Azimuthal Equidistant
#' (AEQD) projection. This supports both longitude/latitude and
#' projected coordinate reference systems.
#'
#' Historical movement locations are weighted using an
#' exponential distance-decay function:
#'
#' The weights are calculated as:
#' \deqn{
#' w_i = \exp\left(-\lambda \frac{d_i}{r}\right)
#' }
#'
#' where \(d_i\) is the distance between the historical location
#' and the latest recorded location, \(r\) is the search radius,
#' and \eqn{\lambda} is the decay parameter.
#'
#' The weights are normalised so that they sum to one.
#' The forecast location is calculated as the weighted average
#' of the subsequent historical locations:
#'
#' \deqn{
#' \hat{x}_{t+h} = \sum_{i=1}^{m} w_i x_{i,t+h},
#' }
#'
#' \deqn{
#' \hat{y}_{t+h} = \sum_{i=1}^{m} w_i y_{i,t+h}.
#' }
#'
#' The predicted location is subsequently transformed back to
#' the original CRS.
#'
#' The tracking identifier, time variable, and coordinate
#' variables are automatically identified using the metadata
#' stored in the `trackable` object.
#'
#' When a tracking identifier is available, observations are
#' processed independently for each tracking unit. Otherwise,
#' all observations are treated as belonging to a single
#' tracking unit.
#'
#' Tracking units or forecasting horizons without suitable
#' historical matches are excluded from the output.
#'
#' @seealso
#' [track_forecast_baseline()],
#' [track_forecast_smooth()],
#' [track_forecast_step()],
#' [track_forecast_step_locationmatch()],
#' [track_forecast_rolling()]
#'
#' @examples
#' \dontrun{
#' # Forecast the next three hours for all elephants
#' track_forecast_weighted_locationmatch(
#'   trk_ele,
#'   horizon = 3,
#'   radius = 500,
#'   lookback = 168,
#'   decay = 0.5
#' )
#' }
#'
#' @export
track_forecast_weighted_locationmatch <- function(
    .data,
    horizon = 1,
    radius = 100,
    lookback = Inf,
    decay = 0.5,
    tolerance = 0.5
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
  
  if (length(radius) != 1 || !is.numeric(radius) ||
      is.na(radius) || !is.finite(radius) || radius <= 0) {
    stop(
      "`radius` must be a positive finite numeric value in metres.",
      call. = FALSE
    )
  }
  
  if (length(decay) != 1 || !is.numeric(decay) ||
      is.na(decay) || !is.finite(decay) || decay <= 0) {
    stop(
      "`decay` must be a positive finite numeric value.",
      call. = FALSE
    )
  }
  
  if (length(lookback) != 1 || !is.numeric(lookback) ||
      is.na(lookback) || lookback <= 0) {
    stop(
      "`lookback` must be a positive numeric value or Inf.",
      call. = FALSE
    )
  }
  
  if (length(tolerance) != 1 || !is.numeric(tolerance) ||
      is.na(tolerance) || !is.finite(tolerance) ||
      tolerance < 0) {
    stop(
      "`tolerance` must be a non-negative finite numeric value.",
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
      "The identifier, time, and coordinate variables must be distinct.",
      call. = FALSE
    )
  }
  
  # Check CRS
  original_crs <- sf::st_crs(.data)
  
  if (is.na(original_crs)) {
    stop(
      "The trackable object must have a defined CRS.",
      call. = FALSE
    )
  }
  
  # Validate datetime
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
  
  # Create spatial points using original CRS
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
  
  # Create local metric CRS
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
  
  # Split observations by tracking identifier
  animals <- if (is.null(id)) {
    list(data)
  } else {
    split(data, data[[id]], drop = TRUE)
  }
  
  # Forecast independently for each tracking unit
  results <- lapply(animals, function(animal_data) {
    
    # Arrange chronologically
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
    
    if (nrow(animal_data) < 2) {
      return(NULL)
    }
    
    # Latest observed location
    last <- animal_data[
      nrow(animal_data),
      ,
      drop = FALSE
    ]
    
    current_time <- last[[time]][1]
    current_x <- last$.metric_x[1]
    current_y <- last$.metric_y[1]
    
    # Historical observations within lookback period
    historical <- animal_data[
      animal_data[[time]] < current_time &
        animal_data[[time]] >= current_time - lookback * 3600,
      ,
      drop = FALSE
    ]
    
    if (nrow(historical) == 0) {
      return(NULL)
    }
    
    # Calculate historical spatial distances in metres
    historical$distance <- sqrt(
      (historical$.metric_x - current_x)^2 +
        (historical$.metric_y - current_y)^2
    )
    
    # Select observations within search radius
    historical <- historical[
      historical$distance <= radius,
      ,
      drop = FALSE
    ]
    
    if (nrow(historical) == 0) {
      return(NULL)
    }
    
    # Generate forecasts for each hourly horizon
    forecasts <- lapply(seq_len(as.integer(horizon)), function(h) {
      
      # Identify subsequent historical observations
      matches <- lapply(seq_len(nrow(historical)), function(i) {
        
        candidate_time <- historical[[time]][i]
        target_time <- candidate_time + h * 3600
        
        # Restrict future observations to available history
        future_indices <- which(
          animal_data[[time]] > candidate_time &
            animal_data[[time]] <= current_time
        )
        
        if (length(future_indices) == 0) {
          return(NULL)
        }
        
        # Find nearest observation to target time
        differences <- abs(
          as.numeric(
            difftime(
              animal_data[[time]][future_indices],
              target_time,
              units = "hours"
            )
          )
        )
        
        nearest <- which.min(differences)
        
        if (differences[nearest] > tolerance) {
          return(NULL)
        }
        
        j <- future_indices[nearest]
        
        tibble::tibble(
          distance = historical$distance[i],
          future_x = animal_data$.metric_x[j],
          future_y = animal_data$.metric_y[j]
        )
      })
      
      matches <- dplyr::bind_rows(matches)
      
      if (nrow(matches) == 0) {
        return(NULL)
      }
      
      # Calculate exponential spatial weights
      weights <- exp(
        -decay * matches$distance / radius
      )
      
      # Normalise weights
      weights <- weights / sum(weights)
      
      # Weighted forecast in metres
      predicted_x <- sum(weights * matches$future_x)
      predicted_y <- sum(weights * matches$future_y)
      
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
      
      # Construct forecast
      forecast <- last
      
      forecast[[time]] <- current_time + h * 3600
      forecast[[x]] <- predicted_coords[1, 1]
      forecast[[y]] <- predicted_coords[1, 2]
      
      # Remove internal variables
      forecast$.metric_x <- NULL
      forecast$.metric_y <- NULL
      forecast$distance <- NULL
      
      # Forecast diagnostics
      forecast$horizon <- h
      forecast$n_matches <- nrow(matches)
      forecast$search_radius <- radius
      
      forecast
    })
    
    dplyr::bind_rows(forecasts)
  })
  
  # Remove tracking units without suitable matches
  results <- Filter(Negate(is.null), results)
  
  if (length(results) == 0) {
    
    output <- tibble::as_tibble(
      data[0, required, drop = FALSE]
    )
    
    output$horizon <- integer()
    output$n_matches <- integer()
    output$search_radius <- double()
    
    return(output)
  }
  
  # Combine forecasts
  dplyr::bind_rows(results)
}
