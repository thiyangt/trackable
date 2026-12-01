library(readr)
library(tidyverse)
female <- read_csv("data-raw/elephant_fixes_2025female.csv")
male <- read_csv("data-raw/elephant_fixes_2025male.csv")

male_tracks <- male |>
  mutate(elephant = recode(elephant, "E01" = "m1"))

female_tracks <- female |>
  mutate(elephant = recode(elephant, "E01" = "f1"))
elephants <- bind_rows(
  male_tracks,
  female_tracks
)
udawalewe <- elephants |> select(elephant, datetime, lon, lat)
usethis::use_data(udawalewe, overwrite = TRUE)
head(udawalewe)
