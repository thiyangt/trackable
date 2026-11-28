#' Generate Rolling Forecasts of Animal Movement
#'
#' Applies a forecasting method repeatedly to successive training
#' datasets to generate rolling forecasts of animal movement.
#' Forecasts are generated separately for each animal.
#'
#' At each forecasting origin, the forecasting method is applied
#' to the observations available up to that point. The training
#' dataset expands as the forecasting origin moves forward.
#' Exactly one forecast is retained at each forecasting origin,
#' corresponding to the specified forecasting horizon.
#'
#' @param .data A `trackable` object containing animal movement
#'   observations.
#' @param forecast_method A forecasting function used to generate
#'   predictions. Defaults to [track_forecast_baseline()].
#'   The function must accept a `trackable` object as its first
#'   argument and return a data frame or tibble containing the
#'   forecast time and predicted coordinates. It should generate
#'   a forecast for the specified horizon.
#' @param n An integer specifying the minimum number of observations
#'   required before generating the first forecast. Defaults to 3.
#'   The interpretation of this argument depends on the forecasting
#'   method.
#' @param horizon A positive numeric value specifying the forecasting
#'   horizon in hours. Defaults to 1. Exactly one forecast is retained
#'   for this horizon at each forecasting origin.
#' @param ... Additional arguments passed to `forecast_method`.
#'
#' @return A tibble containing the rolling forecasts. The output
#'   includes the animal identifier, forecast time, predicted
#'   coordinates, and `forecast_origin`, indicating the time of the
#'   last observation available when each forecast was generated.
#'   One forecast is returned for each successful forecasting origin.
#'
#' @details
#' The function uses an expanding training window. For each animal,
#' the first forecast is generated after at least `n` observations
#' are available. At each subsequent forecasting origin, one
#' additional observation is included in the training dataset.
#'
#' The forecasting method determines how the training observations
#' are used. For example, [track_forecast_baseline()] estimates
#' average movement velocity from historical observations before
#' extrapolating the animal's location.
#'
#' Only one forecast is retained from each forecasting origin.
#' The forecasting method is responsible for generating the
#' prediction at the requested horizon.
#'
#' The function uses the metadata stored in the `trackable` object
#' to identify the animal, time, and coordinate variables.
#'
#' @seealso
#' [track_forecast_baseline()],
#' [track_forecast_regression_locationmatch()]
#'
#' @examples
#' data <- tibble::tibble(
#'   elephant = "E001",
#'   datetime = seq(
#'     as.POSIXct("2022-01-01", tz = "UTC"),
#'     by = "hour",
#'     length.out = 8
#'   ),
#'   lon = c(
#'     80.70, 80.72, 80.75, 80.79,
#'     80.82, 80.84, 80.87, 80.90
#'   ),
#'   lat = c(
#'     7.80, 7.81, 7.83, 7.84,
#'     7.86, 7.87, 7.89, 7.90
#'   )
#' )
#'
#' # Convert to a trackable object before forecasting
#' # trk <- as_trackable(
#' #   data,
#' #   time = datetime,
#' #   id = elephant,
#' #   coords = c("lon", "lat"),
#' #   crs = 4326
#' # )
#'
#' # Generate rolling one-hour-ahead forecasts
#' # forecasts <- track_forecast_rolling(
#' #   trk,
#' #   forecast_method = track_forecast_baseline,
#' #   n = 3,
#' #   horizon = 1
#' # )
#'
#' @export
track_forecast_rolling <- function(
    .data,
    forecast_method = track_forecast_baseline,
    n = 3,
    horizon = 1,
    ...
) {
  
  # Check inputs
  if (!inherits(.data, "trackable")) {
    stop("`.data` must be a trackable object.", call. = FALSE)
  }
  
  if (!is.function(forecast_method)) {
    stop("`forecast_method` must be a function.", call. = FALSE)
  }
  
  if (length(n) != 1 || is.na(n) ||
      !is.numeric(n) || n < 2 || n != as.integer(n)) {
    stop(
      "`n` must be an integer greater than or equal to 2.",
      call. = FALSE
    )
  }
  
  if (length(horizon) != 1 || is.na(horizon) ||
      !is.numeric(horizon) || horizon <= 0) {
    stop(
      "`horizon` must be a positive numeric value.",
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
  
  required <- c(time, x, y, id)
  
  if (any(!required %in% names(.data))) {
    stop(
      "One or more variables specified in the trackable metadata ",
      "are missing from `.data`.",
      call. = FALSE
    )
  }
  
  # Work separately for each animal
  animals <- if (is.null(id)) {
    list(.data)
  } else {
    split(.data, .data[[id]], drop = TRUE)
  }
  
  results <- list()
  counter <- 1L
  
  for (animal_data in animals) {
    
    animal_data <- animal_data |>
      dplyr::arrange(.data[[time]])
    
    n_obs <- nrow(animal_data)
    
    if (n_obs <= n) {
      next
    }
    
    # Generate forecasts using expanding training windows
    for (i in seq.int(n, n_obs - 1L)) {
      
      train_data <- animal_data |>
        dplyr::slice_head(n = i)
      
      forecast_origin <- dplyr::last(train_data[[time]])
      
      # Apply forecasting method
      forecast <- forecast_method(
        train_data,
        n = n,
        horizon = horizon,
        ...
      )
      
      if (is.null(forecast) || nrow(forecast) == 0) {
        next
      }
      
      # Retain exactly one forecast per origin
      forecast <- tibble::as_tibble(forecast) |>
        dplyr::slice_head(n = 1) |>
        dplyr::mutate(
          forecast_origin = forecast_origin,
          .before = 1
        )
      
      results[[counter]] <- forecast
      counter <- counter + 1L
    }
  }
  
  if (length(results) == 0) {
    return(tibble::tibble())
  }
  
  dplyr::bind_rows(results)
}
