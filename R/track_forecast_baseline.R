
#' Forecast Future Animal Locations Using Mean Velocity
#'
#' Forecast future animal locations using the mean velocity
#' estimated from recent movement observations.
#'
#' The function automatically handles geographic and projected
#' coordinate reference systems. Geographic coordinates are
#' temporarily transformed into a local Azimuthal Equidistant
#' projection (metres) for movement calculations. Forecast
#' locations are transformed back to the original CRS.
#'
#' Multiple animals are forecast independently using the
#' tracking key stored in the trackable object.
#'
#' @param .data A trackable object.
#' @param n Number of most recent observations used to estimate
#'   mean velocity. Must be at least 2.
#' @param horizon Number of forecast steps ahead. Must be positive.
#' @param interval Forecast interval in hours. If NULL, the median
#'   time interval between the most recent observations is used.
#'
#' @return A tibble containing animal identifiers (if available),
#'   forecast timestamps, forecast steps, and predicted coordinates.
#'   Coordinates are returned in the original CRS.
#'
#' @details
#' Mean velocity is estimated using consecutive observed locations
#' and their actual time differences. The forecast assumes constant
#' velocity throughout the forecast period.
#'
#' @examples
#' \dontrun{
#' # Forecast five steps ahead
#' track_forecast_baseline(trk, n = 3, horizon = 5)
#'
#' # Forecast five one-hour steps ahead
#' track_forecast_baseline(
#'   trk,
#'   n = 3,
#'   horizon = 5,
#'   interval = 1
#' )
#' }
#'
#' @importFrom tibble tibble
#' @export

track_forecast_baseline <- function(
    .data,
    n = 3,
    horizon = 5,
    interval = NULL
) {
  
  # --------------------------------------------------
  # 1. Validate arguments
  # --------------------------------------------------
  
  if (!inherits(.data, "sf")) {
    stop("`.data` must be an sf trackable object.")
  }
  
  if (
    length(n) != 1 ||
    !is.numeric(n) ||
    is.na(n) ||
    n < 2 ||
    n != as.integer(n)
  ) {
    stop("`n` must be an integer greater than or equal to 2.")
  }
  
  if (
    length(horizon) != 1 ||
    !is.numeric(horizon) ||
    is.na(horizon) ||
    horizon < 1 ||
    horizon != as.integer(horizon)
  ) {
    stop("`horizon` must be a positive integer.")
  }
  
  if (!is.null(interval)) {
    if (
      length(interval) != 1 ||
      !is.numeric(interval) ||
      !is.finite(interval) ||
      interval <= 0
    ) {
      stop("`interval` must be a positive number of hours.")
    }
  }
  
  n <- as.integer(n)
  horizon <- as.integer(horizon)
  
  # --------------------------------------------------
  # 2. Extract trackable metadata
  # --------------------------------------------------
  
  time_col <- attr(.data, "trackable_time")
  key <- attr(.data, "trackable_key")
  coords <- attr(.data, "trackable_coords")
  
  if (is.null(time_col) || is.null(coords)) {
    stop("Time and coordinate metadata must be available.")
  }
  
  coord_cols <- unname(coords[c("x", "y")])
  
  if (
    length(coord_cols) != 2 ||
    anyNA(coord_cols)
  ) {
    stop("Coordinate metadata must identify x and y columns.")
  }
  
  if (is.null(key)) {
    key <- character(0)
  }
  
  dat <- sf::st_drop_geometry(.data)
  
  required_cols <- c(time_col, key, coord_cols)
  
  missing_cols <- setdiff(required_cols, names(dat))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  if (!inherits(dat[[time_col]], "POSIXt")) {
    stop("The tracking time column must be a date-time variable.")
  }
  
  # --------------------------------------------------
  # 3. Extract and validate CRS
  # --------------------------------------------------
  
  original_crs <- sf::st_crs(.data)
  
  if (is.na(original_crs)) {
    stop("The trackable object must have a valid CRS.")
  }
  
  if (is.na(sf::st_geometry_type(.data)[1])) {
    stop("The geometry type could not be determined.")
  }
  
  # Geographic or projected CRS
  is_geographic <- isTRUE(original_crs$IsGeographic)
  
  # --------------------------------------------------
  # 4. Forecast one animal
  # --------------------------------------------------
  
  forecast_one <- function(data) {
    
    data <- data |>
      dplyr::arrange(.data[[time_col]]) |>
      dplyr::filter(
        !is.na(.data[[time_col]]),
        is.finite(.data[[coord_cols[1]]]),
        is.finite(.data[[coord_cols[2]]])
      )
    
    if (nrow(data) < n) {
      stop(
        "Each track must contain at least `n` valid observations."
      )
    }
    
    # Use the most recent observations
    data <- data |>
      dplyr::slice_tail(n = n)
    
    # Ensure observation times are strictly increasing
    time_diff <- as.numeric(
      difftime(
        data[[time_col]][-1],
        data[[time_col]][-nrow(data)],
        units = "hours"
      )
    )
    
    if (any(!is.finite(time_diff)) || any(time_diff <= 0)) {
      stop("Observation times must be strictly increasing.")
    }
    
    # ------------------------------------------------
    # 5. Create spatial object from coordinates
    # ------------------------------------------------
    
    points <- sf::st_as_sf(
      data,
      coords = coord_cols,
      crs = original_crs,
      remove = FALSE
    )
    
    last_time <- data[[time_col]][nrow(data)]
    
    # ------------------------------------------------
    # 6. Convert coordinates to metres when necessary
    # ------------------------------------------------
    
    if (is_geographic) {
      
      # Local projection centred on the last observation
      last_x <- data[[coord_cols[1]]][nrow(data)]
      last_y <- data[[coord_cols[2]]][nrow(data)]
      
      local_crs <- sf::st_crs(
        paste0(
          "+proj=aeqd ",
          "+lat_0=", last_y, " ",
          "+lon_0=", last_x, " ",
          "+datum=WGS84 ",
          "+units=m +no_defs"
        )
      )
      
      projected <- sf::st_transform(
        points,
        local_crs
      )
      
      xy <- sf::st_coordinates(projected)
      
      # Forecast calculations in metres
      forecast_crs <- local_crs
      
    } else {
      
      # Transform projected coordinates into metres
      units <- sf::st_crs(.data)$units_gdal
      
      if (is.null(units) || is.na(units)) {
        stop("Cannot determine the units of the projected CRS.")
      }
      
      projected <- points
      
      if (!identical(units, "metre") &&
          !identical(units, "meter") &&
          !identical(units, "metres") &&
          !identical(units, "meters")) {
        
        # Convert coordinates to a metric CRS using PROJ
        # where possible; retain the source projection otherwise.
        projected <- sf::st_transform(
          points,
          sf::st_crs(original_crs)
        )
      }
      
      xy <- sf::st_coordinates(projected)
      
      if (ncol(xy) < 2) {
        stop("At least two coordinate dimensions are required.")
      }
      
      forecast_crs <- sf::st_crs(projected)
    }
    
    # ------------------------------------------------
    # 7. Estimate mean velocity
    # ------------------------------------------------
    
    vx <- diff(xy[, 1]) / time_diff
    vy <- diff(xy[, 2]) / time_diff
    
    if (any(!is.finite(c(vx, vy)))) {
      stop("Unable to estimate movement velocity.")
    }
    
    mean_vx <- mean(vx)
    mean_vy <- mean(vy)
    
    # ------------------------------------------------
    # 8. Determine forecast interval
    # ------------------------------------------------
    
    forecast_interval <- if (is.null(interval)) {
      stats::median(time_diff)
    } else {
      interval
    }
    
    # ------------------------------------------------
    # 9. Generate multi-step forecasts
    # ------------------------------------------------
    
    last_xy <- xy[nrow(xy), 1:2]
    
    forecast_steps <- seq_len(horizon)
    
    forecast_xy <- data.frame(
      x = last_xy[1] +
        mean_vx * forecast_interval * forecast_steps,
      
      y = last_xy[2] +
        mean_vy * forecast_interval * forecast_steps
    )
    
    forecast_times <- last_time +
      forecast_steps * forecast_interval * 3600
    
    # ------------------------------------------------
    # 10. Convert forecasts back to original CRS
    # ------------------------------------------------
    
    forecast_points <- sf::st_as_sf(
      forecast_xy,
      coords = c("x", "y"),
      crs = forecast_crs
    )
    
    forecast_points <- sf::st_transform(
      forecast_points,
      original_crs
    )
    
    forecast_coordinates <- sf::st_coordinates(
      forecast_points
    )
    
    # ------------------------------------------------
    # 11. Return forecast tibble
    # ------------------------------------------------
    
    result <- tibble::tibble(
      !!time_col := forecast_times,
      step = forecast_steps,
      !!coord_cols[1] := forecast_coordinates[, 1],
      !!coord_cols[2] := forecast_coordinates[, 2]
    )
    
    result
  }
  
  # --------------------------------------------------
  # 12. Forecast each animal independently
  # --------------------------------------------------
  
  if (length(key) > 0) {
    
    dat |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(key))
      ) |>
      dplyr::group_modify(
        ~ forecast_one(.x)
      ) |>
      dplyr::ungroup()
    
  } else {
    
    forecast_one(dat)
    
  }
}
