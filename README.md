
<!-- README.md is generated from README.Rmd. Please edit that file -->

# trackable

<!-- badges: start -->

<!-- badges: end -->

The goal of trackable is to create a data structure and functions for
tracking data analysis.

## Installation

You can install the development version of trackable from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("thiyangt/trackable")
```

``` r
library(trackable)
library(tidyverse)
```

## Use case 1: Pinnewela elephant orphanage

### Data

``` r
library(lubridate)
data("pinnawala")
head(pinnawala)
#> # A tibble: 6 × 4
#>   time  longitude latitude note                          
#>   <chr>     <dbl>    <dbl> <chr>                         
#> 1 08:30      80.4     7.30 Given anchor point            
#> 2 08:40      80.4     7.30 10-min interval (interpolated)
#> 3 08:50      80.4     7.30 10-min interval (interpolated)
#> 4 09:00      80.4     7.30 10-min interval (interpolated)
#> 5 09:10      80.4     7.30 10-min interval (interpolated)
#> 6 09:20      80.4     7.30 10-min interval (interpolated)
pinnawala$animal_id <- rep(1, 53)
pinnawala$datetime <- ymd_hm(
  paste("2026-8-23", pinnawala$time),
  tz = "Asia/Colombo"
)

trk_elephantp <- trackable(
  data = pinnawala,
  time = datetime,
  x = longitude,
  y = latitude,
  key = c("animal_id"),
  crs = 4326
)
trk_elephantp
#> # A trackable: 53 x 6 [0.4D]
#> #> # Key:       animal_id [1]
#> # A tibble: 53 × 6
#>    time  longitude latitude note                   animal_id datetime           
#>    <chr>     <dbl>    <dbl> <chr>                      <dbl> <dttm>             
#>  1 08:30      80.4     7.30 Given anchor point             1 2026-08-23 08:30:00
#>  2 08:40      80.4     7.30 10-min interval (inte…         1 2026-08-23 08:40:00
#>  3 08:50      80.4     7.30 10-min interval (inte…         1 2026-08-23 08:50:00
#>  4 09:00      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:00:00
#>  5 09:10      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:10:00
#>  6 09:20      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:20:00
#>  7 09:30      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:30:00
#>  8 09:40      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:40:00
#>  9 09:50      80.4     7.30 10-min interval (inte…         1 2026-08-23 09:50:00
#> 10 10:00      80.4     7.30 Given anchor point             1 2026-08-23 10:00:00
#> # ℹ 43 more rows
```

``` r
track_validate(trk_elephantp)
#> # A tibble: 6 × 4
#>   check                status n_issues description                              
#>   <chr>                <chr>     <int> <chr>                                    
#> 1 identifiers          PASS          0 Missing tracking identifiers.            
#> 2 timestamps           PASS          0 Missing or invalid timestamps.           
#> 3 duplicate_timestamps PASS          0 Repeated timestamps within tracking grou…
#> 4 chronological_order  PASS          0 Observations not arranged chronologicall…
#> 5 spatial_geometry     PASS          0 Invalid or missing spatial geometries.   
#> 6 coordinate_ranges    PASS          0 Coordinates outside valid longitude/lati…
```

``` r
index_summary(trk_elephantp)
#> Simple feature collection with 1 feature and 7 fields
#> Geometry type: MULTIPOINT
#> Dimension:     XY
#> Bounding box:  xmin: 80.38305 ymin: 7.299905 xmax: 80.39127 ymax: 7.301829
#> Geodetic CRS:  WGS 84
#> # A tibble: 1 × 8
#>   animal_id     n start               end                 sampling_gaps
#>       <dbl> <int> <dttm>              <dttm>              <list>       
#> 1         1    53 2026-08-23 08:30:00 2026-08-23 17:00:00 <dbl [52]>   
#> # ℹ 3 more variables: typical_gap <dbl>, regular <lgl>,
#> #   geometry <MULTIPOINT [°]>
```

### Visualise data

``` r
library(prettymapr)
library(sf)
#> Linking to GEOS 3.13.0, GDAL 3.8.5, PROJ 9.5.1; sf_use_s2() is TRUE
library(ggspatial)
#> Warning: package 'ggspatial' was built under R version 4.6.1

ggplot() +
  geom_sf(data = trk_elephantp, aes(), size = 2) +
  theme_minimal() +
  labs(
    title = "Elephant Daily Life at Pinnewela, Sri Lanka",
    x = NULL,
    y = NULL
  )
```

<img src="man/figures/README-unnamed-chunk-5-1.png" alt="" width="100%" />

``` r
library(ggplot2)
library(sf)
library(ggspatial)
library(prettymapr)
library(dplyr)

ggplot() +
  annotation_map_tile(type = "osm", zoom = 16) +
  geom_sf(data = trk_elephantp, size = 2, colour = "red") +  
  theme_minimal() +
  labs(
    title = "Elephant Daily Life at Pinnewela, Sri Lanka",
    x = NULL,
    y = NULL
  )
#> Zoom: 16
```

<img src="man/figures/README-unnamed-chunk-6-1.png" alt="" width="100%" />

## Forecast

``` r
track_forecast_baseline(trk_elephantp)
#> # A tibble: 5 × 5
#>   animal_id datetime             step longitude latitude
#>       <dbl> <dttm>              <int>     <dbl>    <dbl>
#> 1         1 2026-08-23 17:10:00     1      80.4     7.30
#> 2         1 2026-08-23 17:20:00     2      80.4     7.30
#> 3         1 2026-08-23 17:30:00     3      80.4     7.30
#> 4         1 2026-08-23 17:40:00     4      80.4     7.30
#> 5         1 2026-08-23 17:50:00     5      80.4     7.30
```

## Use case 2: Udawalewe National Park

## Data

``` r
data("udawalewe")
trk_ele <- udawalewe |>
  trackable(
 time = datetime,
 x = lon, y = lat,
 key = c("elephant"), crs = 4326)
trk_ele <- trk_ele |>
   dplyr::mutate(
    month = lubridate::month(datetime)
  )
trk_ele
#> Simple feature collection with 17520 features and 5 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 80.7958 ymin: 6.4912 xmax: 80.87945 ymax: 6.583519
#> Geodetic CRS:  WGS 84
#> # A trackable: 17520 x 5 [12M]
#> #> # Key:       elephant [2]
#> # A tibble: 17,520 × 5
#>    elephant datetime              lon   lat month
#>    <chr>    <dttm>              <dbl> <dbl> <dbl>
#>  1 m1       2025-01-01 00:00:00  80.8  6.51     1
#>  2 m1       2025-01-01 01:00:00  80.8  6.51     1
#>  3 m1       2025-01-01 02:00:00  80.8  6.51     1
#>  4 m1       2025-01-01 03:00:00  80.8  6.50     1
#>  5 m1       2025-01-01 04:00:00  80.8  6.51     1
#>  6 m1       2025-01-01 05:00:00  80.8  6.51     1
#>  7 m1       2025-01-01 06:00:00  80.8  6.53     1
#>  8 m1       2025-01-01 07:00:00  80.8  6.54     1
#>  9 m1       2025-01-01 08:00:00  80.8  6.54     1
#> 10 m1       2025-01-01 09:00:00  80.8  6.54     1
#> # ℹ 17,510 more rows
```

## Track validate

``` r
track_validate(trk_ele)
#> # A tibble: 6 × 4
#>   check                status n_issues description                              
#>   <chr>                <chr>     <int> <chr>                                    
#> 1 identifiers          PASS          0 Missing tracking identifiers.            
#> 2 timestamps           PASS          0 Missing or invalid timestamps.           
#> 3 duplicate_timestamps PASS          0 Repeated timestamps within tracking grou…
#> 4 chronological_order  PASS          0 Observations not arranged chronologicall…
#> 5 spatial_geometry     PASS          0 Invalid or missing spatial geometries.   
#> 6 coordinate_ranges    PASS          0 Coordinates outside valid longitude/lati…
```

## Index summary

``` r
print(index_summary(trk_ele))
#> Simple feature collection with 2 features and 7 fields
#> Geometry type: MULTIPOINT
#> Dimension:     XY
#> Bounding box:  xmin: 80.7958 ymin: 6.4912 xmax: 80.87945 ymax: 6.583519
#> Geodetic CRS:  WGS 84
#> # A tibble: 2 × 8
#>   elephant     n start               end                 sampling_gaps
#>   <chr>    <int> <dttm>              <dttm>              <list>       
#> 1 f1        8760 2025-01-01 00:00:00 2025-12-31 23:00:00 <dbl [8,759]>
#> 2 m1        8760 2025-01-01 00:00:00 2025-12-31 23:00:00 <dbl [8,759]>
#> # ℹ 3 more variables: typical_gap <dbl>, regular <lgl>,
#> #   geometry <MULTIPOINT [°]>
```

## Tracking path

``` r
library(ggplot2)
library(ggspatial)
library(sf)
library(maptiles)
#> Warning: package 'maptiles' was built under R version 4.6.1

# Define full park extent
park_extent <- st_bbox(
  c(
    xmin = 80.75,
    ymin = 6.4167,
    xmax = 81.00,
    ymax = 6.5833
  ),
  crs = st_crs(4326)
)

# Create spatial bounding box
park_area <- st_as_sfc(park_extent)

# Download OSM tiles for the entire area
osm <- get_tiles(
  park_area,
  provider = "OpenStreetMap",
  zoom = 13
)

# Plot elephant movement
ggplot() +
  layer_spatial(osm) +
  geom_path(
    data = trk_ele |> arrange(elephant, datetime),
    aes(x = lon, y = lat, colour = elephant),
    linewidth = 1,
    alpha=0.5
  ) +
  geom_point(
    data = trk_ele,
    aes(x = lon, y = lat, colour = elephant),
    size = 1.5,
    alpha=0.5
  ) +
  facet_wrap(~elephant) +
  labs(
    x = "Longitude",
    y = "Latitude",
    colour = "Elephant"
  ) + scale_colour_manual(
  values = c("#1b9e77", "#d95f02"))+
  theme(  axis.text.x = element_text(
    angle = 45,
    hjust = 1,
    vjust = 1
  ))
```

<img src="man/figures/README-unnamed-chunk-11-1.png" alt="" width="100%" height="100%" />

## Movement features

``` r
movmat <- movement_metrics(
    trk_ele,
    id = "elephant",
    time = "datetime",
    lon = "lon",
    lat = "lat")
movmat
#> # A tibble: 17,520 × 13
#>    elephant datetime              lon   lat            geometry month
#>    <chr>    <dttm>              <dbl> <dbl>         <POINT [°]> <dbl>
#>  1 m1       2025-01-01 00:00:00  80.8  6.51 (80.82811 6.509978)     1
#>  2 m1       2025-01-01 01:00:00  80.8  6.51 (80.82487 6.508076)     1
#>  3 m1       2025-01-01 02:00:00  80.8  6.51   (80.8234 6.50693)     1
#>  4 m1       2025-01-01 03:00:00  80.8  6.50 (80.82685 6.503443)     1
#>  5 m1       2025-01-01 04:00:00  80.8  6.51 (80.82998 6.509813)     1
#>  6 m1       2025-01-01 05:00:00  80.8  6.51 (80.83424 6.514909)     1
#>  7 m1       2025-01-01 06:00:00  80.8  6.53 (80.83831 6.527256)     1
#>  8 m1       2025-01-01 07:00:00  80.8  6.54 (80.83805 6.536752)     1
#>  9 m1       2025-01-01 08:00:00  80.8  6.54  (80.8377 6.537351)     1
#> 10 m1       2025-01-01 09:00:00  80.8  6.54 (80.83625 6.538288)     1
#> # ℹ 17,510 more rows
#> # ℹ 7 more variables: elapsed_time_s <dbl>, step_distance_m <dbl>,
#> #   speed_m_s <dbl>, bearing_deg <dbl>, turn_angle_deg <dbl>,
#> #   cumulative_distance_m <dbl>, displacement_m <dbl>
```

``` r
ggplot(movmat, aes(x = step_km, fill = behaviour)) +
  geom_histogram(
    bins = 30,
    na.rm = TRUE,
    colour = "white",
    alpha = 0.7,
    position = "identity"
  ) +
  scale_x_log10() +
  labs(
    title = "Distribution of Step Lengths by Behaviour",
    x = "Step length (km, log scale)",
    y = "Frequency",
    fill = "Behaviour"
  ) +
  theme_bw()
```

## Home range

``` r
library(ggplot2)
library(sf)

hulls_monthly <- track_hull(
  trk_ele,
  method = "convex",
  by = c("elephant", "month")
)

hulls_monthly <- hulls_monthly |>
  mutate(
    month = factor(month, levels = 1:12, labels = month.abb)
  )
hulls_monthly
#> Simple feature collection with 24 features and 2 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 80.7958 ymin: 6.4912 xmax: 80.87945 ymax: 6.583519
#> Geodetic CRS:  WGS 84
#> Warning in max(dates): no non-missing arguments to max; returning -Inf
#> Warning in min(dates): no non-missing arguments to min; returning Inf
#> # A trackable: 24 x 2 [-InfD]
#> #> # Key:       elephant [2]
#> # A tibble: 24 × 2
#>    elephant month
#>    <chr>    <fct>
#>  1 f1       Jan  
#>  2 f1       Feb  
#>  3 f1       Mar  
#>  4 f1       Apr  
#>  5 f1       May  
#>  6 f1       Jun  
#>  7 f1       Jul  
#>  8 f1       Aug  
#>  9 f1       Sep  
#> 10 f1       Oct  
#> # ℹ 14 more rows
```

``` r
ggplot(hulls_monthly) +
  geom_sf(
    aes(fill = elephant),
    alpha = 0.35,
    colour = "black",
    linewidth = 0.3
  ) +
  facet_wrap(~ month, ncol = 6) +
  scale_fill_manual(
    values = c("f1" = "#E76F51", "m1" = "#2878B5"),
    labels = c("f1" = "Female", "m1" = "Male")
  ) +
  labs(
    title = "Monthly Home Range (Monthly Convex Hull)",
    fill = "Sex"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    strip.text = element_text(face = "bold"),
    panel.grid = element_line(colour = "grey90"),
     axis.text.x = element_text(
    angle = 45,
    hjust = 1,
    vjust = 1
  )
  )
```

<img src="man/figures/README-unnamed-chunk-15-1.png" alt="" width="100%" />
