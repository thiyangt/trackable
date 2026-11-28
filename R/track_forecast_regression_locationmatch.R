#' Forecast Multiple Steps Ahead Using Historical Location Matching
#'
#' Forecast future animal locations using historical location
#' matching and regression.
#'
#' Multiple animals are forecast independently. The function
#' automatically identifies animal identifiers, time variables,
#' coordinate columns and CRS from trackable metadata.
#'
#' Geographic coordinates are transformed into a local metric
#' coordinate system for distance calculations and regression.
#' Predicted locations are transformed back to the original CRS.
#'
#' Forecasts are generated recursively, using each predicted
#' location as the starting location for the next step.
#'
#' @param .data A trackable object.
#' @param horizon Number of forecast steps ahead. Defaults to 1.
#' @param radius Search radius in metres for historical locations.
#' @param lookback Historical search window in hours. Defaults to Inf.
#' @param interval Forecast interval in hours. If NULL, the median
#'   observation interval is estimated for each animal.
#'
#' @return A tibble containing animal identifiers, forecast times,
#'   forecast steps, predicted coordinates and the number of
#'   historical matches.
#'
#' @importFrom tibble tibble
#' @export
track_forecast_regression_locationmatch <- function(
    .data,
    horizon = 5,
    radius = 100,
    lookback = Inf,
    interval = NULL
) {
  
  # --------------------------------------------------
  # 1. Validate arguments
  # --------------------------------------------------
  
  if (!inherits(.data, "sf")) {
    stop("`.data` must be a trackable sf object.")
  }
  
  if (
    length(horizon) != 1 ||
    !is.numeric(horizon) ||
    is.na(horizon) ||
    !is.finite(horizon) ||
    horizon < 1 ||
    horizon != as.integer(horizon)
  ) {
    stop("`horizon` must be a positive integer.")
  }
  
  if (
    length(radius) != 1 ||
    !is.numeric(radius) ||
    !is.finite(radius) ||
    radius <= 0
  ) {
    stop("`radius` must be greater than 0.")
  }
  
  if (
    length(lookback) != 1 ||
    !is.numeric(lookback) ||
    is.na(lookback) ||
    lookback <= 0
  ) {
    stop("`lookback` must be greater than 0.")
  }
  
  if (!is.null(interval)) {
    if (
      length(interval) != 1 ||
      !is.numeric(interval) ||
      !is.finite(interval) ||
      interval <= 0
    ) {
      stop("`interval` must be greater than 0.")
    }
  }
  
  horizon <- as.integer(horizon)
  
  # --------------------------------------------------
  # 2. Extract trackable metadata
  # --------------------------------------------------
  
  id <- attr(.data, "trackable_key")
  time <- attr(.data, "trackable_time")
  coords <- attr(.data, "trackable_coords")
  
  if (is.null(id)) {
    id <- character(0)
  }
  
  if (is.null(time) || is.null(coords)) {
    stop("Time and coordinate metadata must be available.")
  }
  
  x <- unname(coords["x"])
  y <- unname(coords["y"])
  
  if (
    length(x) != 1 ||
    length(y) != 1 ||
    is.na(x) ||
    is.na(y)
  ) {
    stop("Coordinate metadata must identify x and y columns.")
  }
  
  required_cols <- c(id, time, x, y)
  
  missing_cols <- setdiff(
    required_cols,
    names(.data)
  )
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  original_crs <- sf::st_crs(.data)
  
  if (is.na(original_crs)) {
    stop("A valid CRS is required.")
  }
  
  if (!inherits(.data[[time]], "POSIXt")) {
    stop("The time column must be a date-time variable.")
  }
  
  if (any(sf::st_is_empty(.data))) {
    stop("The trackable object contains empty geometries.")
  }
  
  # --------------------------------------------------
  # 3. Transform coordinates into local metric CRS
  # --------------------------------------------------
  
  geographic <- sf::st_transform(.data, 4326)
  
  centre <- sf::st_coordinates(
    sf::st_centroid(
      sf::st_union(sf::st_geometry(geographic))
    )
  )
  
  local_crs <- sf::st_crs(
    paste0(
      "+proj=aeqd ",
      "+lat_0=", centre[1, 2], " ",
      "+lon_0=", centre[1, 1], " ",
      "+datum=WGS84 ",
      "+units=m +no_defs"
    )
  )
  
  projected <- sf::st_transform(
    geographic,
    local_crs
  )
  
  xy <- sf::st_coordinates(projected)
  
  data <- sf::st_drop_geometry(.data)
  
  data$.forecast_x <- xy[, 1]
  data$.forecast_y <- xy[, 2]
  
  data <- data |>
    dplyr::filter(
      !is.na(.data[[time]]),
      is.finite(.data$.forecast_x),
      is.finite(.data$.forecast_y)
    )
  
  # --------------------------------------------------
  # 4. Forecast one animal
  # --------------------------------------------------
  
  forecast_one <- function(data) {
    
    data <- data |>
      dplyr::arrange(.data[[time]])
    
    if (nrow(data) < 5) {
      stop("At least five observations are required per animal.")
    }
    
    # Determine forecast interval
    time_diff <- as.numeric(
      diff(data[[time]]),
      units = "secs"
    ) / 3600
    
    if (any(time_diff <= 0)) {
      stop("Observation times must be strictly increasing.")
    }
    
    forecast_interval <- if (is.null(interval)) {
      stats::median(time_diff)
    } else {
      interval
    }
    
    # Current observed location
    current_time <- tail(data[[time]], 1)
    current_x <- tail(data$.forecast_x, 1)
    current_y <- tail(data$.forecast_y, 1)
    
    # Store forecasts
    forecasts <- vector("list", horizon)
    
    # ------------------------------------------------
    # 5. Generate forecasts recursively
    # ------------------------------------------------
    
    for (step in seq_len(horizon)) {
      
      # Historical observations
      history <- data |>
        dplyr::filter(
          .data[[time]] < current_time
        ) |>
        dplyr::mutate(
          distance = sqrt(
            (.data$.forecast_x - current_x)^2 +
              (.data$.forecast_y - current_y)^2
          ),
          elapsed = as.numeric(
            difftime(
              current_time,
              .data[[time]],
              units = "hours"
            )
          )
        ) |>
        dplyr::filter(
          .data$distance <= radius,
          .data$elapsed <= lookback
        )
      
      # Match historical locations with future locations
      matches <- lapply(
        seq_len(nrow(history)),
        function(i) {
          
          target_time <- history[[time]][i] +
            forecast_interval * 3600
          
          difference <- abs(
            as.numeric(
              difftime(
                data[[time]],
                target_time,
                units = "hours"
              )
            )
          )
          
          valid <- which(
            data[[time]] > history[[time]][i] &
              difference <= 0.25
          )
          
          if (length(valid) == 0) {
            return(NULL)
          }
          
          j <- valid[which.min(difference[valid])]
          
          tibble::tibble(
            x = history$.forecast_x[i],
            y = history$.forecast_y[i],
            future_x = data$.forecast_x[j],
            future_y = data$.forecast_y[j]
          )
        }
      ) |>
        dplyr::bind_rows()
      
      if (nrow(matches) < 3) {
        stop(
          "Insufficient historical analogues for animal ",
          if (length(id) > 0) {
            as.character(data[[id[1]]][1])
          } else {
            "track"
          },
          " at forecast step ", step,
          ". Found ", nrow(matches), " matches."
        )
      }
      
      # Fit regression models
      model_x <- stats::lm(
        future_x ~ x + y,
        data = matches
      )
      
      model_y <- stats::lm(
        future_y ~ x + y,
        data = matches
      )
      
      newdata <- data.frame(
        x = current_x,
        y = current_y
      )
      
      # Predict next location
      predicted_x <- as.numeric(
        stats::predict(model_x, newdata)
      )
      
      predicted_y <- as.numeric(
        stats::predict(model_y, newdata)
      )
      
      # Store forecast
      forecasts[[step]] <- tibble::tibble(
        step = step,
        forecast_time = current_time +
          forecast_interval * 3600,
        predicted_x = predicted_x,
        predicted_y = predicted_y,
        n_matches = nrow(matches)
      )
      
      # Update current location for next step
      current_x <- predicted_x
      current_y <- predicted_y
      
      current_time <- current_time +
        forecast_interval * 3600
    }
    
    dplyr::bind_rows(forecasts)
  }
  
  # --------------------------------------------------
  # 6. Forecast each animal independently
  # --------------------------------------------------
  
  if (length(id) > 0) {
    
    forecasted <- data |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(id))
      ) |>
      dplyr::group_modify(
        ~ forecast_one(.x)
      ) |>
      dplyr::ungroup()
    
  } else {
    
    forecasted <- forecast_one(data)
    
  }
  
  # --------------------------------------------------
  # 7. Transform forecast coordinates back to original CRS
  # --------------------------------------------------
  
  forecast_points <- sf::st_as_sf(
    forecasted,
    coords = c("predicted_x", "predicted_y"),
    crs = local_crs
  )
  
  forecast_points <- sf::st_transform(
    forecast_points,
    original_crs
  )
  
  result_xy <- sf::st_coordinates(forecast_points)
  
  forecasted[[x]] <- result_xy[, 1]
  forecasted[[y]] <- result_xy[, 2]
  
  # --------------------------------------------------
  # 8. Return result
  # --------------------------------------------------
  
  forecasted |>
    dplyr::rename(
      !!time := forecast_time
    ) |>
    dplyr::select(
      dplyr::all_of(id),
      dplyr::all_of(time),
      step,
      dplyr::all_of(x),
      dplyr::all_of(y),
      n_matches
    )
}
