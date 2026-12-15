# Extract BIRDBASE data foo the set of species available in rNest
# BIRDBASE see https://www.nature.com/articles/s41597-025-05615-3
# Downloaded on dec 15, 2026
# Requirement: download the spreadsheet

library(readxl)
library(dplyr)
library(janitor)
library(stringr)

b_dat <- read_excel(
  "inst/nesting_parameters/BIRDBASE_v2025-1.xlsx",
  sheet = "Data",
  skip = 1
) |>
  clean_names() |>
  mutate(
    latin_name = str_squish(latin_bird_life_ioc_clements_avi_list),
    english_name = str_squish(english_name_bird_life_ioc_clements_avi_list)
  )

# bird list from
load("data/birdgroupings.rda")

rnest_dat <- birdgroupings[, 1:6] |>
  clean_names() |>
  mutate(
    latin_name = str_squish(scientific_name),
    english_name = str_squish(english_name)
  )

rnest_dat$latin_name[
  !(tolower(rnest_dat$latin_name) %in%
    tolower(b_dat$latin_name) |
    tolower(rnest_dat$english_name) %in% tolower(b_dat$english_name))
]

# "Larus thayeri" -> "Larus glaucoides"
# "Ammodramus leconteii" -> "Ammospiza leconteii"
# "Acanthis hornemanni" -> "Carduelis hornemanni"

rnest_dat <- rnest_dat |>
  mutate(
    latin_name = replace_values(
      latin_name,
      "Larus thayeri" ~ "Larus glaucoides",
      "Ammodramus leconteii" ~ "Ammospiza leconteii",
      "Acanthis hornemanni" ~ "Acanthis flammea"
    )
  )

b_dat |>
  filter(
    tolower(latin_name) %in%
      tolower(rnest_dat$latin_name) |
      tolower(english_name) %in% tolower(rnest_dat$english_name)
  ) |>
  write.csv("birdbase_subset.csv")
