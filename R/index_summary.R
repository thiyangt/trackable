#' Summarise the Time Index of a Trackable Object
#'
#' Provides a summary of the temporal index for each unique combination
#' of key variables in a `trackable` object. The function calculates the
#' number of observations, the starting and ending timestamps, the
#' sampling gaps between consecutive observations, and the typical
#' sampling interval.
#'
#' Sampling regularity is assessed separately for each key combination.
#' A time series is considered regular when all observed sampling gaps
#' are identical. Otherwise, it is classified as irregular.
#'
#' @param x A `trackable` object containing a temporal index and one or
#'   more key variables.
#'
#' @return A tibble with one row for each unique combination of key
#'   variables and the following columns:
#'   \describe{
#'     \item{key variables}{The variables identifying each track or
#'       individual.}
#'     \item{n}{The number of observations.}
#'     \item{start}{The starting timestamp of the time series.}
#'     \item{end}{The ending timestamp of the time series.}
#'     \item{sampling_gaps}{A list-column containing the observed
#'       sampling gaps in minutes.}
#'     \item{typical_gap}{The median sampling gap in minutes.}
#'     \item{regular}{A logical value indicating whether all observed
#'       sampling gaps are identical.}
#'   }
#'
#' @details
#' The temporal index and key variables are obtained from the
#' `trackable_time` and `trackable_key` attributes, respectively.
#'
#' Observations are ordered by the key variables and temporal index
#' before calculating the sampling gaps. Sampling gaps are calculated
#' as the elapsed time, in minutes, between consecutive observations
#' within each key combination.
#'
#' The first observation in each group has no preceding observation
#' and is therefore excluded from the sampling gap calculations.
#'
#' Regularity is determined using the number of distinct non-missing
#' sampling gaps. A series with a single distinct sampling gap is
#' considered regular.
#'
#' @seealso
#' [trackable()], [tsibble::as_tsibble()]
#'
#' @export
index_summary <- function(x) {
  
  stopifnot(inherits(x, "trackable"))
  
  time_col <- attr(x, "trackable_time")
  key_cols <- attr(x, "trackable_key")
  
  if (is.null(time_col) || !time_col %in% names(x)) {
    stop("Invalid time index.")
  }
  
  if (is.null(key_cols) || !all(key_cols %in% names(x))) {
    stop("Invalid key variables.")
  }
  
  x |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(c(key_cols, time_col)))
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(key_cols))
    ) |>
    dplyr::mutate(
      sampling_gap = as.numeric(
        difftime(
          .data[[time_col]],
          dplyr::lag(.data[[time_col]]),
          units = "mins"
        )
      )
    ) |>
    dplyr::summarise(
      n = dplyr::n(),
      start = min(.data[[time_col]], na.rm = TRUE),
      end = max(.data[[time_col]], na.rm = TRUE),
      sampling_gaps = list(stats::na.omit(sampling_gap)),
      typical_gap = stats::median(sampling_gap, na.rm = TRUE),
      regular = dplyr::n_distinct(
        sampling_gap, na.rm = TRUE
      ) == 1,
      .groups = "drop"
    )
}