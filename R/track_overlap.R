#' Calculate Overlap Between Animal Home Ranges
#'
#' Estimate home ranges using kernel utilization distributions and
#' calculate pairwise spatial overlap between animals.
#'
#' @param x A `trackable` object containing animal tracking locations.
#' @param level The percentage contour used to estimate home ranges.
#'   Default is 95.
#' @param method The overlap measure. Either `"jaccard"` or `"overlap"`.
#' @param h Smoothing parameter passed to [adehabitatHR::kernelUD()].
#'   Default is `"href"`.
#' @param grid Grid size passed to [adehabitatHR::kernelUD()].
#'   Default is 100.
#' @param extent Grid extent passed to [adehabitatHR::kernelUD()].
#'   Default is 1.
#' @param ... Additional arguments passed to
#'   [adehabitatHR::kernelUD()].
#'
#' @return A tibble containing animal pairs, intersection area,
#'   union area, and the selected overlap measure.
#'
#' @examples
#' \dontrun{
#' track_overlap(elephant_tracks)
#' track_overlap(elephant_tracks, level = 50)
#' track_overlap(elephant_tracks, method = "overlap")
#' }
#'
#' @export
track_overlap <- function(
    x,
    level = 95,
    method = c("jaccard", "overlap"),
    h = "href",
    grid = 100,
    extent = 1,
    ...) {
  
  method <- match.arg(method)
  
  # Validate input
  if (!inherits(x, "trackable") || !inherits(x, "sf")) {
    stop("`x` must be a trackable object.", call. = FALSE)
  }
  
  if (length(level) != 1 ||
      !is.numeric(level) ||
      is.na(level) ||
      level <= 0 ||
      level >= 100) {
    stop(
      "`level` must be a single percentage between 0 and 100.",
      call. = FALSE
    )
  }
  
  id <- attr(x, "trackable_key")
  
  if (is.null(id) || length(id) != 1 || !id %in% names(x)) {
    stop(
      "A valid animal identifier must be available in `trackable_key`.",
      call. = FALSE
    )
  }
  
  if (is.na(sf::st_crs(x))) {
    stop("The tracking data must have a defined CRS.", call. = FALSE)
  }
  
  if (anyNA(x[[id]])) {
    stop("Animal identifiers cannot contain missing values.",
         call. = FALSE)
  }
  
  # Check point geometry
  geom_type <- unique(as.character(sf::st_geometry_type(x)))
  
  if (!all(geom_type == "POINT")) {
    stop(
      "`x` must contain POINT geometries.",
      call. = FALSE
    )
  }
  
  # Remove empty geometries
  x <- x[!sf::st_is_empty(x), ]
  
  if (nrow(x) == 0) {
    stop("No valid tracking locations found.", call. = FALSE)
  }
  
  # Transform geographic coordinates to a suitable UTM CRS
  if (sf::st_is_longlat(x)) {
    
    coords <- sf::st_coordinates(x)
    
    lon <- mean(range(coords[, "X"], na.rm = TRUE))
    lat <- mean(range(coords[, "Y"], na.rm = TRUE))
    
    zone <- floor((lon + 180) / 6) + 1
    zone <- max(1, min(60, zone))
    
    epsg <- if (lat >= 0) {
      32600 + zone
    } else {
      32700 + zone
    }
    
    x <- sf::st_transform(x, epsg)
  }
  
  # Check that the resulting CRS is projected
  if (sf::st_is_longlat(x)) {
    stop(
      "A projected CRS is required for home-range area calculations.",
      call. = FALSE
    )
  }
  
  # Prepare animal identifier
  x$.animal <- factor(x[[id]])
  
  animal_ids <- levels(droplevels(x$.animal))
  
  if (length(animal_ids) < 2) {
    stop(
      "At least two animals are required to calculate overlap.",
      call. = FALSE
    )
  }
  
  # Convert to SpatialPointsDataFrame
  spatial_x <- methods::as(
    x[, ".animal", drop = FALSE],
    "Spatial"
  )
  
  # Estimate kernel utilization distributions
  ud <- adehabitatHR::kernelUD(
    spatial_x[".animal"],
    h = h,
    grid = grid,
    extent = extent,
    ...
  )
  
  # Extract home-range polygons
  hr <- adehabitatHR::getverticeshr(
    ud,
    percent = level
  )
  
  hr_sf <- sf::st_as_sf(hr)
  
  # Recover animal identifiers from polygon data
  if (".animal" %in% names(hr_sf)) {
    hr_sf$.animal <- as.character(hr_sf$.animal)
  } else if ("id" %in% names(hr_sf)) {
    hr_sf$.animal <- as.character(hr_sf$id)
  } else {
    hr_sf$.animal <- rownames(hr_sf)
  }
  
  # Combine multiple polygons belonging to the same animal
  hr_sf <- hr_sf |>
    dplyr::group_by(.data$.animal) |>
    dplyr::summarise(
      do_union = TRUE,
      .groups = "drop"
    )
  
  # Calculate home-range areas
  areas <- sf::st_area(hr_sf)
  names(areas) <- hr_sf$.animal
  
  # Generate all unique animal pairs
  pairs <- utils::combn(
    hr_sf$.animal,
    2,
    simplify = FALSE
  )
  
  # Calculate pairwise overlap
  results <- lapply(pairs, function(pair) {
    
    animal_1 <- pair[1]
    animal_2 <- pair[2]
    
    geom_1 <- hr_sf[hr_sf$.animal == animal_1, ]
    geom_2 <- hr_sf[hr_sf$.animal == animal_2, ]
    
    area_1 <- as.numeric(areas[animal_1])
    area_2 <- as.numeric(areas[animal_2])
    
    intersection <- sf::st_intersection(
      sf::st_geometry(geom_1),
      sf::st_geometry(geom_2)
    )
    
    intersection_area <- if (
      length(intersection) == 0 ||
      all(sf::st_is_empty(intersection))
    ) {
      0
    } else {
      sum(as.numeric(sf::st_area(intersection)))
    }
    
    union_area <- area_1 + area_2 - intersection_area
    
    overlap_value <- if (method == "jaccard") {
      if (union_area > 0) {
        intersection_area / union_area
      } else {
        NA_real_
      }
    } else {
      if (min(area_1, area_2) > 0) {
        intersection_area / min(area_1, area_2)
      } else {
        NA_real_
      }
    }
    
    tibble::tibble(
      animal_1 = animal_1,
      animal_2 = animal_2,
      intersection_area = intersection_area,
      union_area = union_area,
      overlap = overlap_value
    )
  })
  
  dplyr::bind_rows(results)
}
