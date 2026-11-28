#' Forecast Animal Locations Using Historical Step Displacements
#'
#' Forecasts animal locations by identifying historical observations
#' close to the latest recorded location and using their subsequent
#' movement displacements. The median historical displacement is
#' used to estimate future locations.
#'
#' All spatial calculations are performed internally in metres using
#' a local metric projection. Forecast coordinates are transformed
#' back to the original CRS and coordinate units.
#'
#' @param .data A `trackable` object containing movement observations
#'   for one or more tracking units. The object must have a defined
#'   coordinate reference system (CRS).
#' @param horizon A positive integer specifying the number of hourly
#'   forecasting steps. Forecasts are generated from 1 hour up to
#'   `horizon`. Defaults to 3.
#' @param radius Initial spatial search radius in metres.
#'   Defaults to 100.
#' @param lookback Historical search window in hours. Defaults to `Inf`,
#'   which considers all available historical observations.
#' @param tolerance Maximum acceptable difference, in hours, between
#'   the target forecast time and the nearest observed timestamp.
#'   Defaults to 0.5.
#' @param max_radius Maximum spatial search radius in metres used
#'   when expanding the initial search radius. Defaults to 5000.
#'
#' @return A tibble containing the tracking unit identifier (if
#'   available), forecast timestamps, predicted coordinates,
#'   number of historical matches, and spatial search radius used.
#'   Forecast coordinates retain the original CRS and coordinate
#'   units. The original variable names specified in the `trackable`
#'   metadata are retained.
#'
#' @details
#' Historical observations are selected based on their spatial
#' proximity to the latest recorded location and their occurrence
#' within the specified lookback period.
#'
#' Coordinates are transformed internally to a local
#' Azimuthal Equidistant (AEQD) projection with metre units.
#' This allows consistent distance and displacement calculations
#' regardless of whether the input CRS uses longitude and latitude
#' or projected coordinates.
#'
#' For each selected historical observation at time \(t_i\), the
#' function identifies the nearest subsequent observation to
#' \(t_i+h\), where \(h\) is the forecasting horizon.
#'
#' Historical displacement vectors are calculated as:
#'
#' \deqn{
#' \Delta x_i = x_{t_i+h} - x_{t_i}, \qquad
#' \Delta y_i = y_{t_i+h} - y_{t_i}.
#' }
#'
#' The median displacement components are used to forecast
#' the future location:
#'
#' \deqn{
#' \hat{x}_{t+h} = x_t + \mathrm{median}(\Delta x_i),
#' }
#'
#' \deqn{
#' \hat{y}_{t+h} = y_t + \mathrm{median}(\Delta y_i).
#' }
#'
#' The forecast location is subsequently transformed back to the
#' original CRS.
#'
#' The spatial search radius is progressively expanded when no
#' historical matches are available within the initial radius.
#' The search continues until matches are found or the maximum
#' radius is reached.
#'
#' The tracking identifier, time variable, and coordinate variables
#' are automatically identified using the metadata stored in the
#' `trackable` object.
#'
#' When a tracking identifier is available, observations are
#' processed independently for each identifier value. Otherwise,
#' observations are treated as belonging to a single tracking unit.
#'
#' Duplicate timestamps are removed independently within each
#' tracking unit. Historical matches are restricted to observations
#' occurring before or at the latest recorded time.
#'
#' Both `radius` and `max_radius` are expressed in metres,
#' independently of the original CRS.
#'
#' @seealso
#' [track_forecast_baseline()],
#' [track_forecast_smooth()],
#' [track_forecast_rolling()]
#'
#' @examples
#' \dontrun{
#' track_forecast_step_locationmatch(
#'   trk_ele,
#'   horizon = 3,
#'   radius = 100,
#'   lookback = 168,
#'   tolerance = 0.5,
#'   max_radius = 5000
#' )
#' }
#'
#' @export
track_forecast_step_locationmatch <- function(
    .data,
    horizon = 3,
    radius = 100,
    lookback = Inf,
    tolerance = 0.5,
    max_radius = 5000
) {
  
  # Check trackable object
  if (!inherits(.data, "trackable")) {
    stop("`.data` must be a trackable object.", call. = FALSE)
  }
  
  if (!inherits(.data, "sf")) {
    stop("`.data` must inherit from `sf`.", call. = FALSE)
  }
  
  # Validate parameters
  if (length(horizon) != 1 || !is.numeric(horizon) ||
      is.na(horizon) || !is.finite(horizon) ||
      horizon < 1 || horizon != as.integer(horizon)) {
    stop("`horizon` must be a positive integer.", call. = FALSE)
  }
  
  if (length(radius) != 1 || !is.numeric(radius) ||
      is.na(radius) || !is.finite(radius) || radius <= 0) {
    stop(
      "`radius` must be a positive finite numeric value in metres.",
      call. = FALSE
    )
  }
  
  if (length(max_radius) != 1 || !is.numeric(max_radius) ||
      is.na(max_radius) || !is.finite(max_radius) ||
      max_radius < radius) {
    stop(
      "`max_radius` must be greater than or equal to `radius`.",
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
  
  # Extract metadata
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
  
  # Check CRS
  original_crs <- sf::st_crs(.data)
  
  if (is.na(original_crs)) {
    stop(
      "The trackable object must have a defined CRS.",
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
  
  # Create spatial points using the original CRS
  points <- sf::st_as_sf(
    data,
    coords = c(x, y),
    crs = original_crs,
    remove = FALSE
  )
  
  # Transform to longitude/latitude to determine
  # the centre of the tracking area
  points_ll <- sf::st_transform(points, 4326)
  
  ll_coords <- sf::st_coordinates(points_ll)
  
  centre_lon <- mean(ll_coords[, 1])
  centre_lat <- mean(ll_coords[, 2])
  
  # Create a local metre-based AEQD projection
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
  
  # Transform all observations to metres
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
    
    if (nrow(animal_data) < 2) {
      return(NULL)
    }
    
    # Latest observed location
    last <- animal_data[nrow(animal_data), , drop = FALSE]
    
    current_time <- last[[time]][1]
    current_x <- last$.metric_x[1]
    current_y <- last$.metric_y[1]
    
    # Historical observations within lookback period
    history <- animal_data[
      animal_data[[time]] < current_time &
        animal_data[[time]] >= current_time - lookback * 3600,
      ,
      drop = FALSE
    ]
    
    if (nrow(history) == 0) {
      return(NULL)
    }
    
    # Calculate spatial distance in metres
    history$distance <- sqrt(
      (history$.metric_x - current_x)^2 +
        (history$.metric_y - current_y)^2
    )
    
    # Generate forecasts for each hourly horizon
    forecasts <- lapply(seq_len(as.integer(horizon)), function(h) {
      
      # Find historical movement matches
      find_matches <- function(search_radius) {
        
        candidates <- history[
          history$distance <= search_radius,
          ,
          drop = FALSE
        ]
        
        if (nrow(candidates) == 0) {
          return(NULL)
        }
        
        matches <- lapply(seq_len(nrow(candidates)), function(i) {
          
          candidate_time <- candidates[[time]][i]
          target_time <- candidate_time + h * 3600
          
          # Subsequent observations up to current time
          future_indices <- which(
            animal_data[[time]] > candidate_time &
              animal_data[[time]] <= current_time
          )
          
          if (length(future_indices) == 0) {
            return(NULL)
          }
          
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
          
          # Historical displacement in metres
          tibble::tibble(
            dx = animal_data$.metric_x[j] -
              candidates$.metric_x[i],
            dy = animal_data$.metric_y[j] -
              candidates$.metric_y[i]
          )
        })
        
        dplyr::bind_rows(matches)
      }
      
      # Expand search radius when necessary
      search_radius <- radius
      matches <- find_matches(search_radius)
      
      while (is.null(matches) || nrow(matches) == 0) {
        
        if (search_radius >= max_radius) {
          return(NULL)
        }
        
        search_radius <- min(
          search_radius * 2,
          max_radius
        )
        
        matches <- find_matches(search_radius)
      }
      
      # Median historical displacement in metres
      dx_hat <- stats::median(matches$dx)
      dy_hat <- stats::median(matches$dy)
      
      # Predicted location in metric coordinates
      predicted_x <- current_x + dx_hat
      predicted_y <- current_y + dy_hat
      
      # Transform predicted location back to original CRS
      predicted_point <- sf::st_sfc(
        sf::st_point(c(predicted_x, predicted_y)),
        crs = metric_crs
      )
      
      predicted_original <- sf::st_transform(
        predicted_point,
        original_crs
      )
      
      original_coords <- sf::st_coordinates(predicted_original)
      
      # Generate forecast
      forecast <- last
      
      forecast[[time]] <- current_time + h * 3600
      forecast[[x]] <- original_coords[1, 1]
      forecast[[y]] <- original_coords[1, 2]
      
      # Remove internal working variables
      forecast$.metric_x <- NULL
      forecast$.metric_y <- NULL
      
      # Add forecast diagnostics
      forecast$n_matches <- nrow(matches)
      forecast$search_radius <- search_radius
      
      forecast
    })
    
    dplyr::bind_rows(forecasts)
  })
  
  # Combine forecasts
  results <- Filter(Negate(is.null), results)
  
  if (length(results) == 0) {
    
    output <- tibble::as_tibble(
      data[0, required, drop = FALSE]
    )
    
    output$n_matches <- integer()
    output$search_radius <- double()
    
    return(output)
  }
  
  dplyr::bind_rows(results)
}
