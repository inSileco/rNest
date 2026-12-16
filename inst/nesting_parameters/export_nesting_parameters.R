# Build the table of nesting parameters of all the species of Rousseu and
# Drolet (2017), with the columns of `nesting_parameters_subset` (except the
# last three: `data`, `AOUsort` and `remarks`).
#
# * clutch, cmin, laying, incub, start and rearing: report, see reading_nesting_parameter_ocr.R
# * cmax: `clutch_max` of BIRDBASE, see from_birdbase.R
# * codes and names: `birdgroupings`
#
# Run from the package root, after reading_nesting_parameter_ocr.R and from_birdbase.R.

library(dplyr)
library(tidyr)

np <- read.csv(
  "inst/nesting_parameters/nesting_parameters_ocr.csv",
  encoding = "UTF-8"
)
bb <- read.csv("inst/nesting_parameters/birdbase_subset.csv")
load("data/birdgroupings.rda")
load("data/nesting_parameters_subset.rda")


# ---- Species codes ----------------------------------------------------------
# Species pooled in the report (e.g. "CAGO/CACG") get one row each, with the
# same parameters. WEFL (Western Flycatcher) is the former name of COFL and PSFL
# together: it is not in `birdgroupings`.
# The other codes are newer than those of `birdgroupings`.
np <- np |>
  separate_longer_delim(species_code, delim = "/") |>
  filter(species_code != "WEFL") |>
  mutate(
    species_code = replace_values(
      species_code,
      "COGA" ~ "COMO", # Common Gallinule
      "WISN" ~ "COSN", # Wilson's Snipe
      "ROPI" ~ "RODO", # Rock Pigeon
      "BADO" ~ "BDOW", # Barred Owl
      "EWPW" ~ "WPWI", # Eastern Whip-poor-will
      "GRFL" ~ "GFLY", # Gray Flycatcher
      "YEWA" ~ "YWAR", # Yellow Warbler
      "NESP" ~ "NSTS" # Nelson's Sparrow
    )
  )

# ---- Names and maximum clutch size ------------------------------------------
# BIRDBASE is matched on English names first: where a species was split, the
# scientific name of `birdgroupings` can be that of the Old World species (e.g.
# Circus cyaneus is now the Hen Harrier, the Northern Harrier is C. hudsonius).
species <- birdgroupings |>
  mutate(
    species_code = Species_ID,
    common_name = English_Name,
    scientific_name = Scientific_Name,
    nom_commun = French_Name,
    # same replacements as in from_birdbase.R
    latin_name = replace_values(
      Scientific_Name,
      "Larus thayeri" ~ "Larus glaucoides",
      "Ammodramus leconteii" ~ "Ammospiza leconteii",
      "Acanthis hornemanni" ~ "Acanthis flammea"
    ),
    cmax = coalesce(
      bb$clutch_max[match(tolower(common_name), tolower(bb$english_name))],
      bb$clutch_max[match(tolower(latin_name), tolower(bb$latin_name))]
    ),
    .keep = "none"
  )

# ---- Table ------------------------------------------------------------------
nesting_parameters <- np |>
  select(
    species_code, clutch, cmin, laying, incub, start = start_code, rearing
  ) |>
  mutate(sp = species_code) |>
  left_join(species, by = "species_code", relationship = "one-to-one") |>
  arrange(match(species_code, birdgroupings$Species_ID)) |>
  select(all_of(
    setdiff(names(nesting_parameters_subset), c("data", "AOUsort", "remarks"))
  ))

stopifnot(
  all(nesting_parameters$species_code %in% birdgroupings$Species_ID),
  !anyDuplicated(nesting_parameters$species_code),
  !anyNA(nesting_parameters$cmax)
)

# The report and BIRDBASE are independent sources, so the maximum can be below
# the estimated clutch size. The values are kept as they are.
low <- filter(nesting_parameters, cmax < clutch)
if (nrow(low)) {
  message(
    "cmax (BIRDBASE) below clutch (report): ",
    paste(low$species_code, collapse = ", ")
  )
}

# write.csv(
#   nesting_parameters,
#   "inst/nesting_parameters/nesting_parameters.csv",
#   row.names = FALSE,
#   na = "",
#   fileEncoding = "UTF-8"
# )

save(nesting_parameters, file = "data/nesting_parameters.rda")
