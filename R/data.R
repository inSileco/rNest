# Documentation of the datasets in data/.
#
# Most definitions come from Rousseu and Drolet (2017), the report rNest was
# written for. Where the meaning of a column could not be traced, the
# documentation says so.

#' Characteristics and groups of the birds breeding in Canada
#'
#' Taxonomy, legal status, habitat, nest type and migration of 436 bird species
#' breeding in Canada. The interface ([rNest()]) uses them to build groups of
#' species.
#'
#' The groups offered in the interface are read from `MBCA_2011_Final`,
#' `Species_gr1`, `Species_gr2`, `Habitat1` to `Habitat3`, `Nest_Type1` to
#' `Nest_Type3` and `model`, as set in `inst/extdata/species_groups.yml`.
#'
#' The columns in capitals (`CAV`, `COL`, `TF`, ...) are flags: 1 when the
#' species belongs to the category and `NA` otherwise (never 0). They repeat
#' the information of the habitat and nest type columns, with a few
#' differences.
#'
#' `Habitat4`, `Nest_Reused` and the `BCR` columns are empty.
#'
#' `model` does not match the final selection of models in Rousseu and Drolet
#' (2017): 72 species with `model = 0` have published dates in
#' [rnest_results], and 2 species with `model = 1` (`SUSC` and `HASP`) have
#' none.
#'
#' @format A data frame with 436 rows (one per species, in taxonomic order) and
#' 49 variables:
#' \describe{
#'   \item{Species_ID}{4-letter species code of the American Ornithologists'
#'     Union (AOU). It is the `species_code` of the other datasets.}
#'   \item{oldSpecies_ID}{other 4-letter code, for 7 species; empty otherwise.
#'     Despite the name of the column, it is the newer code for six of them,
#'     the one printed in Rousseu and Drolet (2017): `COGA` (for `COMO`),
#'     `WISN` (`COSN`), `ROPI` (`RODO`), `BADO` (`BDOW`), `EWPW` (`WPWI`) and
#'     `NESP` (`NSTS`). Only `CANG` (`CAGO`) is a former code.}
#'   \item{English_Name}{English name.}
#'   \item{French_Name}{French name.}
#'   \item{Scientific_Name}{scientific name. The taxonomy is that of the
#'     original package and some names have changed since.}
#'   \item{MBCA_2011_Final}{is the species protected under the Migratory Birds
#'     Convention Act? `"Yes"` (federal responsibility, 363 species) or `"No"`
#'     (73 species).}
#'   \item{mclutch}{1 if the species can lay several clutches in a season (37
#'     species), 0 otherwise.}
#'   \item{cavity}{1 for cavity nesters (65 species), 0 otherwise. More
#'     restrictive than `CAV`.}
#'   \item{Species_gr1}{type of bird: `"Landbirds"`, `"Shorebirds"`,
#'     `"Waterbirds"` or `"Waterfowl"`.}
#'   \item{Species_gr2}{finer group of related species, 47 in all (e.g.
#'     `"Geese"`, `"Owls and allies"`, `"Wood-Warblers"`).}
#'   \item{miggroup}{broad taxonomic group: `"npasserines"` (landbirds other
#'     than passerines), `"passerines"`, `"sparrows"`, `"shorebirds"`,
#'     `"waterbirds"` or `"waterfowl"`. Despite its name, it does not describe
#'     migration.}
#'   \item{Habitat1}{main nesting habitat: `"tf"` (forest), `"to"` (open) or
#'     `"we"` (wetland).}
#'   \item{Habitat2}{second nesting habitat, same codes; empty if none.}
#'   \item{Habitat3}{third nesting habitat, same codes; empty if none.}
#'   \item{Habitat4}{always `NA`.}
#'   \item{Nest_Type1}{main nest type or location: `"gro"` (ground), `"wat"`
#'     (water), `"bot"` (vegetation), `"cav"` (cavity), `"man"` (man-made
#'     structure), `"cli"` (cliff), `"col"` (colony) or `"par"` (brood
#'     parasite).}
#'   \item{Nest_Type2}{second nest type, same codes; empty if none.}
#'   \item{Nest_Type3}{third nest type, same codes; empty if none.}
#'   \item{Mig_W}{migratory strategy in western Canada: `"res"` (resident),
#'     `"sd"`, `"md"` or `"ld"` (short-, mid- or long-distance migrant).
#'     `"na"` is a character string, presumably for species that do not breed
#'     in the region.}
#'   \item{Mig_C}{migratory strategy in central Canada, same codes.}
#'   \item{Mig_E}{migratory strategy in eastern Canada, same codes.}
#'   \item{size}{group of species of similar size and habits, 14 in all:
#'     `"alcid"`, `"corvid"`, `"cuckoo"`, `"game"`, `"gull"`, `"heron"`,
#'     `"medium"`, `"owl"`, `"pelagic"`, `"raptor"`, `"shorebird"`,
#'     `"small"`, `"songbird"` or `"waterfowl"`.}
#'   \item{CAV}{flag: nests in cavities.}
#'   \item{COL}{flag: nests in colonies.}
#'   \item{Nest_Reused}{always `NA`.}
#'   \item{BCR03}{always `NA`. The `BCR` columns are named after the Bird
#'     Conservation Regions of Canada.}
#'   \item{BCR04}{always `NA`.}
#'   \item{BCR05}{always `NA`.}
#'   \item{BCR06}{always `NA`.}
#'   \item{BCR07}{always `NA`.}
#'   \item{BCR08}{always `NA`.}
#'   \item{BCR09}{always `NA`.}
#'   \item{BCR10}{always `NA`.}
#'   \item{BCR11}{always `NA`.}
#'   \item{BCR12}{always `NA`.}
#'   \item{BCR14}{always `NA`.}
#'   \item{TF}{flag: nests in forest.}
#'   \item{TO}{flag: the main habitat (`Habitat1`) is open. Species for which
#'     open habitat is only the second or third one are not flagged.}
#'   \item{WE}{flag: nests in wetlands.}
#'   \item{SS}{flag whose meaning is not documented. It is set for 37 species,
#'     mostly seabirds, gulls, terns and coastal shorebirds.}
#'   \item{WAT}{flag: nests on water.}
#'   \item{GRO}{flag: nests on the ground.}
#'   \item{BOT}{flag: nests in vegetation.}
#'   \item{CLI}{flag: nests on cliffs.}
#'   \item{MAN}{flag: nests on man-made structures.}
#'   \item{Family_Sci}{scientific name of the family.}
#'   \item{Family_CmName_EN}{English name of the family.}
#'   \item{AOU_Sort_Order}{rank of the species in the AOU taxonomic order.}
#'   \item{model}{was the phenology model of the species accepted (1, 241
#'     species) or rejected (0, 195 species)? See Details.}
#' }
#' @references Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds
#' in Canada. Canadian Wildlife Service, Technical Report Series No. 533,
#' Environment and Climate Change Canada, Québec Region, Québec, Canada,
#' xxii + 314 p. <https://publications.gc.ca/site/eng/9.843360/publication.html>
#' @source Compiled by Francois Rousseu and Bruno Drolet for the original
#' version of rNest.
#' @seealso [predictions], [rnest_results], [specodistricts]
#' @examples
#' # federally protected species nesting in cavities
#' birds <- rNest::birdgroupings
#' birds |>
#'   subset(MBCA_2011_Final == "Yes" & CAV == 1, c(Species_ID, English_Name)) |>
#'   head()
"birdgroupings"

#' Boundaries of the ecodistricts of Canada
#'
#' Vertices of the polygons of the 1,021 ecodistricts of the National
#' Ecological Framework for Canada, as a table. The interface ([rNest()])
#' builds its map of ecodistricts from it.
#'
#' Each row is a vertex. The vertices of a ring share the same `group`, and the
#' rings of a feature share the same `id`. The columns are those returned by
#' `ggplot2::fortify()` for a spatial layer. Coordinates are longitudes and
#' latitudes in NAD83 (EPSG:4269).
#'
#' `id` holds six fields separated by `_`, for example
#' `"ALBERTA_1000_A4_A4_Alberta_Alberta"`:
#'
#' 1. province or territory, in French and in capitals;
#' 2. ecodistrict number, as in the other datasets;
#' 3. nesting zone before the final grouping, `NODATA` when there was none;
#' 4. final nesting zone (see Rousseu and Drolet 2017, Chapter 4);
#' 5. province or territory, in English;
#' 6. province or territory, in French.
#'
#' An ecodistrict that spans several provinces or nesting zones has several
#' `id`, so there are 1,239 `id` for 1,021 ecodistricts. Some accented letters
#' of the French names are corrupted (e.g. in field 6 for Quebec): use the
#' English names to select a province.
#'
#' @format A data frame with 928,874 rows (one per vertex) and 7 variables:
#' \describe{
#'   \item{long}{longitude, in decimal degrees.}
#'   \item{lat}{latitude, in decimal degrees.}
#'   \item{order}{rank of the vertex, in drawing order.}
#'   \item{hole}{is the ring a hole in a polygon?}
#'   \item{piece}{number of the ring within its feature (`id`).}
#'   \item{group}{identifier of the ring: `id` and `piece`, separated by a
#'     dot.}
#'   \item{id}{identifier of the feature, see Details.}
#' }
#' @references Marshall, I.B., P.H. Schut and M. Ballard. 1999. A National
#' Ecological Framework for Canada: Attribute Data. Agriculture and Agri-Food
#' Canada, Research Branch, Centre for Land and Biological Resources Research,
#' and Environment Canada, State of the Environment Directorate, Ecozone
#' Analysis Branch, Ottawa/Hull.
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533.
#' @source National Ecological Framework for Canada (Marshall et al. 1999), with
#' the nesting zones of Rousseu and Drolet (2017).
#' @seealso [specodistricts], [predictions], [rnest_results]
#' @examples
#' head(rNest::ecodistrictscsv)
#'
#' # outline of ecodistrict 1000
#' eco <- rNest::ecodistrictscsv
#' eco <- eco[grepl("_1000_", eco$id, fixed = TRUE), ]
#' plot(eco$long, eco$lat, type = "n", asp = 1.6)
#' for (ring in split(eco, eco$group)) polygon(ring$long, ring$lat)
"ecodistrictscsv"

#' Nesting parameters of 379 bird species
#'
#' Clutch size and length of the nesting stages of the 379 species with an
#' account in Rousseu and Drolet (2017). The table has the columns that
#' [chronology()] and [active.nest()] need, as [nesting_parameters_subset]
#' does, and can be given to them as `nparam`.
#'
#' `clutch`, `cmin`, `laying`, `incub`, `start` and `rearing` are the
#' parameters printed under the map of each species account (Part 2 of the
#' report), as a code such as `C3-MC3-I13-R15-Slast-L1`. The accounts are
#' scanned images, so the codes were read with optical character recognition
#' (OCR) and range-checked; see
#' `inst/nesting_parameters/reading_nesting_parameter_ocr.R`.
#'
#' The report gives no maximum clutch size: `cmax` comes from BIRDBASE
#' (Şekercioğlu et al. 2025), matched on the English name of the species, then
#' on its scientific name. The two sources are independent, and `cmax` is below
#' `clutch` for three species (`NOBO`, `WTPT` and `WEGR`).
#'
#' Codes and names are those of [birdgroupings]. Eight codes of the report are
#' more recent and were replaced by those of [birdgroupings] (e.g. `WISN`,
#' Wilson's Snipe, is `COSN`). Species that share an account in the report
#' (`CAGO` and `CACG`, `WIWR` and `PAWR`, `COFL` and `PSFL`) have one row each,
#' with the same parameters.
#'
#' The report gives no parameters for the Eastern Yellow Wagtail (`EYWA`): only
#' `cmax` and the names are filled in for this species. The 57 species of
#' [birdgroupings] without an account are not in the table.
#'
#' The seven species of [nesting_parameters_subset] have different values there
#' for at least one parameter (e.g. `clutch` is 3 for the American Robin here,
#' and 4 there).
#'
#' @format A data frame with 379 rows (one per species, in the taxonomic order
#' of [birdgroupings]) and 12 variables:
#' \describe{
#'   \item{common_name}{English name.}
#'   \item{clutch}{estimated clutch size (number of eggs), used when the clutch
#'     size of a nest cannot be inferred from its visits (`C` in the report).}
#'   \item{cmin}{minimum clutch size: a nest with fewer eggs is assumed to be
#'     in the laying stage (`MC`).}
#'   \item{cmax}{maximum clutch size (`clutch_max` in BIRDBASE). It is 9.5 for
#'     the Green-winged Teal (`GWTE`) and a whole number for the other
#'     species.}
#'   \item{laying}{laying interval: number of days between two consecutive
#'     eggs (`L`).}
#'   \item{incub}{length of the incubation, in days (`I`).}
#'   \item{start}{onset of the incubation: number of the egg with which it
#'     starts (1 for the first egg, 2 for the second, etc.), 998 for the
#'     penultimate egg or 999 for the last egg (`S1`, `S2`..., `Sblast` and
#'     `Slast` in the report). It is 999 for 330 species.}
#'   \item{rearing}{number of days the young spend in the nest (`R`). It is 1
#'     for the 107 species whose young leave the nest soon after hatching, such
#'     as the ducks.}
#'   \item{sp}{4-letter AOU species code (`Species_ID` in [birdgroupings]).}
#'   \item{scientific_name}{scientific name.}
#'   \item{nom_commun}{French name.}
#'   \item{species_code}{4-letter AOU species code, same as `sp`.}
#' }
#' @references Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds
#' in Canada. Canadian Wildlife Service, Technical Report Series No. 533,
#' Environment and Climate Change Canada, Québec Region, Québec, Canada,
#' xxii + 314 p. <https://publications.gc.ca/site/eng/9.843360/publication.html>
#'
#' Şekercioğlu, Ç.H., K.D. Kittelberger, F.M.M. Mota, A.N. Buxton, N. Orton,
#' A. DeNiro, E.R. Buechley, J.J. Horns, J.D. Blount, J. Socci and
#' M.H.C. Neate-Clegg. 2025. BIRDBASE: a global dataset of avian biogeography,
#' conservation, ecology and life history traits. Scientific Data 12: 1558.
#' <https://doi.org/10.1038/s41597-025-05615-3>
#' @source Species accounts of Rousseu and Drolet (2017) and BIRDBASE
#' v2025-1, downloaded in December 2026; see
#' `inst/nesting_parameters/export_nesting_parameters.R`.
#' @seealso [nesting_parameters_subset], [chronology()], [active.nest()],
#' [birdgroupings]
#' @examples
#' head(rNest::nesting_parameters)
#'
#' # nesting parameters of the American Robin
#' vars <- c("clutch", "cmin", "cmax", "laying", "incub", "start", "rearing")
#' rNest::nesting_parameters[
#'   rNest::nesting_parameters$species_code == "AMRO",
#'   vars
#' ]
"nesting_parameters"

#' Nesting parameters of seven bird species
#'
#' Clutch size and length of the nesting stages of the seven species found in
#' [nestwatch]. [chronology()] and [active.nest()] use these parameters when
#' none are given (`nparam = NULL`), and they show the format expected for other
#' species.
#'
#' The functions need `clutch`, `cmin`, `cmax`, `laying`, `incub`, `start` and
#' `rearing`, along with the species code (`sp` and `species_code`). The other
#' columns are informative.
#'
#' Rousseu and Drolet (2017) give the parameters they used for each species in
#' Part 2 of their report. Clutch sizes (`clutch` and `cmin`) were inferred
#' from the nest records, `clutch` being the most frequent number of eggs in
#' most cases. The other parameters were largely compiled by Denis Lepage (Bird
#' Studies Canada) from the Life Histories of North American Birds (Bent
#' 1919-1968), and completed with The Birds of North America Online.
#'
#' @format A data frame with 7 rows (one per species) and 15 variables:
#' \describe{
#'   \item{common_name}{English name.}
#'   \item{clutch}{estimated clutch size (number of eggs), used when the clutch
#'     size of a nest cannot be inferred from its visits.}
#'   \item{cmin}{minimum clutch size: a nest with fewer eggs is assumed to be
#'     in the laying stage.}
#'   \item{cmax}{maximum clutch size.}
#'   \item{laying}{laying interval: number of days between two consecutive
#'     eggs.}
#'   \item{incub}{length of the incubation, in days.}
#'   \item{start}{onset of the incubation: number of the egg with which it
#'     starts (1 for the first egg, 2 for the second, etc.), 998 for the
#'     penultimate egg or 999 for the last egg. It is 999 for the seven
#'     species.}
#'   \item{rearing}{number of days the young spend in the nest. It is 1 for
#'     species whose young leave the nest soon after hatching, such as the
#'     Mallard.}
#'   \item{sp}{4-letter AOU species code.}
#'   \item{scientific_name}{scientific name, missing for five species.}
#'   \item{nom_commun}{French name, missing for five species.}
#'   \item{species_code}{4-letter AOU species code, same as `sp`.}
#'   \item{data}{empty.}
#'   \item{AOUsort}{rank of the species in taxonomic order. The ranks differ
#'     from those of `AOU_Sort_Order` in [birdgroupings].}
#'   \item{remarks}{empty.}
#' }
#' @references Bent, A.C. 1919-1968. Life Histories of North American Birds.
#' Smithsonian Institution, United States National Museum Bulletin, United
#' States Government Printing Office.
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533.
#'
#' The Birds of North America Online (A. Poole, Ed.). Ithaca:
#' Cornell Laboratory of Ornithology; Retrieved from The Birds of North America
#' Online database, URL: http://bna.birds.cornell.edu/BNA/, AUG 2005.
#' @source Excerpt of the parameters compiled for Rousseu and Drolet (2017).
#' @seealso [nesting_parameters] for the parameters of 379 species,
#' [chronology()], [active.nest()], [nestwatch]
#' @examples
#' vars <- c("sp", "clutch", "laying", "incub", "rearing")
#' rNest::nesting_parameters_subset[, vars]
"nesting_parameters_subset"

#' Nest visits from Project NestWatch
#'
#' A small excerpt from the Project NestWatch database (Bird Studies Canada, now
#' Birds Canada): 24 visits to 10 nests of 7 species, between 1959 and 2002. It
#' shows the format expected by [active.nest()] and [chronology()].
#'
#' The database presented here has been filtered and modified to be usable by
#' rNest. Each row is a visit. [chronology()] needs `nest_id`, `visit_id`,
#' `species_code`, `date`, `eggs` and `young`, and uses `status_code` if there
#' is one.
#'
#' In `eggs` and `young`, -1 means that there were eggs or young but that their
#' number is unknown.
#'
#' The columns `initiation` to `span_error` hold chronologies estimated
#' beforehand with rNest. They describe the nest, so they are repeated for all
#' its visits. `active.nest(useprecalc = TRUE)` reads them instead of estimating
#' them again.
#'
#' @format A data frame with 24 rows (one per visit) and 46 variables:
#' \describe{
#'   \item{nest_id}{identifier of the nest.}
#'   \item{status_code}{Project NestWatch code describing the nest, the adults
#'     or the young at the visit; `NA` if none was given. The codes that
#'     indicate a nesting stage are listed in Table 1.1 of Rousseu and Drolet
#'     (2017); see also the argument `lsc` of [chronology()].}
#'   \item{visit_id}{number of the visit to the nest.}
#'   \item{month}{month of the visit.}
#'   \item{day}{day of the month of the visit.}
#'   \item{time}{time of the visit, in decimal hours (14.5 is 14:30). Many
#'     values are 0, probably when the time was not recorded.}
#'   \item{eggs}{number of eggs, -1 if unknown.}
#'   \item{young}{number of young, -1 if unknown.}
#'   \item{deadyg}{number of dead young.}
#'   \item{bhco_eggs}{number of eggs of Brown-headed Cowbird, a brood
#'     parasite.}
#'   \item{bhco_young}{number of young of Brown-headed Cowbird.}
#'   \item{bhco_deadyg}{number of dead young of Brown-headed Cowbird.}
#'   \item{nest_no}{number of the nest record in its original collection.}
#'   \item{user_id}{identifier of the observer.}
#'   \item{year}{year of the visit.}
#'   \item{species_code}{4-letter AOU species code.}
#'   \item{species_code2}{second species code, empty here.}
#'   \item{statprov_code}{2-letter code of the province.}
#'   \item{county_code}{code of the county, empty if unknown.}
#'   \item{post_code}{postal code, empty if unknown.}
#'   \item{square_id}{identifier of the survey square, empty here.}
#'   \item{loc_label}{label of the location, often built from the original
#'     collection and `nest_no`.}
#'   \item{loc_type}{type of location, always `"NEST_REC"` (nest record).}
#'   \item{name}{name of the location.}
#'   \item{description}{free description of the location or of the nest.}
#'   \item{coordinates_source}{how the coordinates were obtained (e.g.
#'     `"MAP"`), mostly empty.}
#'   \item{coordinates_type}{datum of the coordinates (`"NAD83"`).}
#'   \item{lat}{latitude, in decimal degrees.}
#'   \item{lon}{longitude, in decimal degrees.}
#'   \item{utm_zone}{UTM zone, `NA` here.}
#'   \item{utm_easting}{UTM easting, `NA` here.}
#'   \item{utm_northing}{UTM northing, `NA` here.}
#'   \item{altitude}{altitude, as text and without unit; empty if unknown.}
#'   \item{data_source}{collection the record comes from: historical nest
#'     records of Ontario (`"NRHISTONT"`), Quebec (`"NRHISTQUE"`) or the
#'     Maritimes (`"NRHISTMAR"`), `"BIRDSOFBC"` (British Columbia), `"WEBFORM"`
#'     (online form) or `"FAN"` (not documented).}
#'   \item{date}{date of the visit, as text (`"YYYY-MM-DD"`).}
#'   \item{type_nw_code}{what `status_code` refers to: `"adult"`, `"young"` or
#'     `"success"`. Not used by rNest.}
#'   \item{stage_code}{nesting stage derived from `status_code`. It is computed
#'     again by [chronology()] and [active.nest()].}
#'   \item{outcome}{outcome of the nest according to `status_code`:
#'     `"success"` or `"unknown"`. Not used by rNest.}
#'   \item{nbvisit}{number of visits to the nest.}
#'   \item{sp}{4-letter AOU species code, same as `species_code`.}
#'   \item{region}{region of the nest, `NA` here. [active.nest()] fills it when
#'     a layer is given.}
#'   \item{initiation}{estimated date of the first egg, as text.}
#'   \item{fledging}{estimated date at which the young left the nest, as text.}
#'   \item{warning}{reason why the chronology could not be estimated, `NA`
#'     otherwise.}
#'   \item{len_active}{theoretical number of days during which the nest is
#'     active, from the [nesting_parameters_subset] of the species (laying,
#'     incubation and rearing).}
#'   \item{span_error}{uncertainty of the estimated dates: number of days over
#'     which the chronology can be shifted and still agree with the visits. 1
#'     means that only one chronology is possible.}
#' }
#' @references BSC. 2011. Project NestWatch. Bird Studies Canada / Études
#' d'oiseaux Canada, URL: http://www.bsc-eoc.org
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533.
#' @source Project NestWatch, Bird Studies Canada (now Birds Canada).
#' @seealso [active.nest()], [chronology()], [nesting_parameters_subset]
#' @examples
#' nests <- rNest::nestwatch
#' nests[1:5, c("nest_id", "species_code", "date", "eggs", "young")]
"nestwatch"

#' Nesting dates predicted by species and ecodistrict (original package)
#'
#' Start and end of the nesting period of 335 species in 1,004 ecodistricts,
#' predicted from the mean annual temperature. They are used by the prediction
#' mode of the interface ([rNest()]).
#'
#' The models are quantile regressions described in Chapter 2 of Rousseu and
#' Drolet (2017). The dates of the first egg and of the departure from the nest,
#' backcalculated with rNest, are explained by the species and by the mean
#' annual temperature of the ecodistrict. The effect of the temperature depends
#' on the migratory strategy, the tendency to breed early or late and the
#' capacity to lay several clutches.
#'
#' Predictions are given for ecodistricts within the breeding range of the
#' species (see [specodistricts]). There are none for the 17 ecodistricts
#' without mean annual temperature.
#'
#' These are **not** the published predictions, which are in [rnest_results]:
#'
#' * the dates differ. For the same species and ecodistrict, the published
#'   initiation is later (median of 3 days) and the published fledging earlier
#'   (median of 7 days). The quantiles used here are not documented;
#' * 24 species are only found here. They are the species whose models were
#'   rejected in the report because of their poor fit.
#'
#' @format A data frame with 239,074 rows (two per species and ecodistrict) and
#' 4 variables:
#' \describe{
#'   \item{ecodistrict}{ecodistrict number (see [ecodistrictscsv]).}
#'   \item{type}{`"initiation"` (first egg, start of the nesting period) or
#'     `"fledging"` (departure from the nest, end of the nesting period).}
#'   \item{species_code}{4-letter AOU species code (`Species_ID` in
#'     [birdgroupings]).}
#'   \item{jul}{predicted date, in days since the start of the year (1 is
#'     January 1), with decimals.}
#' }
#' @references Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds
#' in Canada. Canadian Wildlife Service, Technical Report Series No. 533,
#' Environment and Climate Change Canada, Québec Region, Québec, Canada,
#' xxii + 314 p. <https://publications.gc.ca/site/eng/9.843360/publication.html>
#' @source Models of Francois Rousseu and Bruno Drolet, distributed with the
#' original version of rNest.
#' @seealso [rnest_results], [specodistricts], [birdgroupings]
#' @examples
#' # nesting period of the American Robin in ecodistrict 431
#' rNest::predictions |>
#'   subset(species_code == "AMRO" & ecodistrict == 431)
"predictions"

#' Published nesting dates by species and ecodistrict
#'
#' Start and end of the nesting period of 311 species in 1,004 ecodistricts, as
#' published by Birds Canada on NatureCounts. They are the results of Rousseu
#' and Drolet (2017) and serve as a reference for new models.
#'
#' The nesting period runs from the date when 10% of the first eggs are laid to
#' the date when 90% of the nests have been left by the young. Both dates are
#' predicted with quantile regressions from the mean annual temperature of the
#' ecodistrict (see [predictions] for a summary of the models). According to the
#' Nesting Calendar Query Tool, the uncertainty of the dates can reach 10 days
#' or more.
#'
#' Each species has one row for each ecodistrict of its breeding range, except
#' the 17 ecodistricts without mean annual temperature.
#'
#' Names follow the taxonomy used by NatureCounts when the data were downloaded,
#' which is more recent than that of [birdgroupings]: 23 English names and 45
#' scientific names have no exact match there (e.g. `"Hen Harrier"` for the
#' Northern Harrier, or `"Redpoll (Common)"`). Joining the two datasets by name
#' therefore loses species.
#'
#' @format A data frame with 108,774 rows (one per species and ecodistrict) and
#' 11 variables:
#' \describe{
#'   \item{speciesScientific}{scientific name.}
#'   \item{districtID}{ecodistrict number, as in `ecodistrict` in [predictions]
#'     and `ecodis` in [specodistricts].}
#'   \item{initiation}{predicted start of the nesting period (10% of the first
#'     eggs laid), in days since the start of the year, with decimals.}
#'   \item{fledging}{predicted end of the nesting period (90% of the nests left
#'     by the young), in days since the start of the year, with decimals.}
#'   \item{ecoregionNameEn}{English name of the ecoregion the ecodistrict
#'     belongs to (194 ecoregions).}
#'   \item{speciesFrench}{French name of the species.}
#'   \item{ecoregionNameFn}{French name of the ecoregion (the column is spelled
#'     `Fn` in the original table).}
#'   \item{speciesEnglish}{English name of the species.}
#'   \item{speciesID}{numeric identifier of the species in NatureCounts.}
#'   \item{districtNameFr}{French name of the ecodistrict.}
#'   \item{districtNameEn}{English name of the ecodistrict. Two ecodistricts
#'     (146 and 865) are both named Miner River: use `districtID` to identify
#'     them.}
#' }
#' @references Rousseu, F. and B. Drolet. 2015. Prediction of the nesting
#' phenology of birds in Canada. In: J. Hussell and D. Lepage. Bird Nesting
#' Calendar Query Tool. Project NestWatch. Bird Studies Canada.
#' <https://www.naturecounts.ca/apps/rnest/index.jsp?lang=EN>
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533, Environment and
#' Climate Change Canada, Québec Region, Québec, Canada, xxii + 314 p.
#' <https://publications.gc.ca/site/eng/9.843360/publication.html>
#' @source Table `Rnest` of NatureCounts (Birds Canada), downloaded in December
#' 2026 with `naturecounts::nc_query_table()`; see
#' `inst/analysis/rnest_results.R`.
#' @seealso [predictions], [specodistricts], [birdgroupings]
#' @examples
#' head(rNest::rnest_results)
#'
#' # nesting period of the American Robin in ecodistrict 431
#' rNest::rnest_results |>
#'   subset(
#'     speciesEnglish == "American Robin" & districtID == 431,
#'     c(districtNameEn, initiation, fledging)
#'   )
"rnest_results"

#' Breeding range of the species, by ecodistrict
#'
#' Presence of 373 bird species in each of the 1,021 ecodistricts of Canada
#' during the breeding season. The interface ([rNest()]) uses it to map the
#' range of a species.
#'
#' A species is considered present in an ecodistrict when its breeding range
#' overlaps it (Rousseu and Drolet 2017, Section 2.2). The range maps came from
#' NatureServe and BirdLife International. The ecodistricts of a species are
#' therefore a coarse version of its range, which can extend beyond the true
#' limits.
#'
#' Not all the species have predicted dates: 335 have some in [predictions] and
#' 311 in [rnest_results].
#'
#' @format A data frame with 1,021 rows (one per ecodistrict) and 374 variables:
#' the ecodistrict number, then one logical variable per species, named after
#' its 4-letter AOU code (`Species_ID` in [birdgroupings]). It is `TRUE` when
#' the ecodistrict is in the breeding range of the species.
#' \describe{
#'   \item{ecodis}{ecodistrict number (see [ecodistrictscsv]).}
#'   \item{GWFG}{Greater White-fronted Goose.}
#'   \item{SNGO}{Snow Goose.}
#'   \item{ROGO}{Ross's Goose.}
#'   \item{BRAN}{Brant.}
#'   \item{CAGO}{Canada Goose.}
#'   \item{MUSW}{Mute Swan.}
#'   \item{TRUS}{Trumpeter Swan.}
#'   \item{TUSW}{Tundra Swan.}
#'   \item{WODU}{Wood Duck.}
#'   \item{GADW}{Gadwall.}
#'   \item{AMWI}{American Wigeon.}
#'   \item{ABDU}{American Black Duck.}
#'   \item{MALL}{Mallard.}
#'   \item{BWTE}{Blue-winged Teal.}
#'   \item{CITE}{Cinnamon Teal.}
#'   \item{NSHO}{Northern Shoveler.}
#'   \item{NOPI}{Northern Pintail.}
#'   \item{GWTE}{Green-winged Teal.}
#'   \item{CANV}{Canvasback.}
#'   \item{REDH}{Redhead.}
#'   \item{RNDU}{Ring-necked Duck.}
#'   \item{GRSC}{Greater Scaup.}
#'   \item{LESC}{Lesser Scaup.}
#'   \item{KIEI}{King Eider.}
#'   \item{COEI}{Common Eider.}
#'   \item{SUSC}{Surf Scoter.}
#'   \item{WWSC}{White-winged Scoter.}
#'   \item{BLSC}{Black Scoter.}
#'   \item{LTDU}{Long-tailed Duck.}
#'   \item{BUFF}{Bufflehead.}
#'   \item{COGO}{Common Goldeneye.}
#'   \item{BAGO}{Barrow's Goldeneye.}
#'   \item{HOME}{Hooded Merganser.}
#'   \item{COME}{Common Merganser.}
#'   \item{RBME}{Red-breasted Merganser.}
#'   \item{RUDU}{Ruddy Duck.}
#'   \item{CAQU}{California Quail.}
#'   \item{NOBO}{Northern Bobwhite.}
#'   \item{RUGR}{Ruffed Grouse.}
#'   \item{GRSG}{Greater Sage-Grouse.}
#'   \item{SPGR}{Spruce Grouse.}
#'   \item{WIPT}{Willow Ptarmigan.}
#'   \item{ROPT}{Rock Ptarmigan.}
#'   \item{WTPT}{White-tailed Ptarmigan.}
#'   \item{DUGR}{Dusky Grouse.}
#'   \item{STGR}{Sharp-tailed Grouse.}
#'   \item{WITU}{Wild Turkey.}
#'   \item{RTLO}{Red-throated Loon.}
#'   \item{PALO}{Pacific Loon.}
#'   \item{COLO}{Common Loon.}
#'   \item{PBGR}{Pied-billed Grebe.}
#'   \item{HOGR}{Horned Grebe.}
#'   \item{RNGR}{Red-necked Grebe.}
#'   \item{EAGR}{Eared Grebe.}
#'   \item{WEGR}{Western Grebe.}
#'   \item{DCCO}{Double-crested Cormorant.}
#'   \item{AWPE}{American White Pelican.}
#'   \item{AMBI}{American Bittern.}
#'   \item{LEBI}{Least Bittern.}
#'   \item{GBHE}{Great Blue Heron.}
#'   \item{GREG}{Great Egret.}
#'   \item{CAEG}{Cattle Egret.}
#'   \item{GRHE}{Green Heron.}
#'   \item{BCNH}{Black-crowned Night-Heron.}
#'   \item{TUVU}{Turkey Vulture.}
#'   \item{OSPR}{Osprey.}
#'   \item{BAEA}{Bald Eagle.}
#'   \item{NOHA}{Northern Harrier.}
#'   \item{SSHA}{Sharp-shinned Hawk.}
#'   \item{COHA}{Cooper's Hawk.}
#'   \item{NOGO}{Northern Goshawk.}
#'   \item{RSHA}{Red-shouldered Hawk.}
#'   \item{BWHA}{Broad-winged Hawk.}
#'   \item{SWHA}{Swainson's Hawk.}
#'   \item{RTHA}{Red-tailed Hawk.}
#'   \item{FEHA}{Ferruginous Hawk.}
#'   \item{RLHA}{Rough-legged Hawk.}
#'   \item{GOEA}{Golden Eagle.}
#'   \item{AMKE}{American Kestrel.}
#'   \item{MERL}{Merlin.}
#'   \item{GYRF}{Gyrfalcon.}
#'   \item{PEFA}{Peregrine Falcon.}
#'   \item{PRFA}{Prairie Falcon.}
#'   \item{YERA}{Yellow Rail.}
#'   \item{KIRA}{King Rail.}
#'   \item{VIRA}{Virginia Rail.}
#'   \item{SORA}{Sora.}
#'   \item{COMO}{Common Gallinule.}
#'   \item{AMCO}{American Coot.}
#'   \item{SACR}{Sandhill Crane.}
#'   \item{BBPL}{Black-bellied Plover.}
#'   \item{AMGP}{American Golden-Plover.}
#'   \item{SEPL}{Semipalmated Plover.}
#'   \item{PIPL}{Piping Plover.}
#'   \item{KILL}{Killdeer.}
#'   \item{BNST}{Black-necked Stilt.}
#'   \item{AMAV}{American Avocet.}
#'   \item{SPSA}{Spotted Sandpiper.}
#'   \item{SOSA}{Solitary Sandpiper.}
#'   \item{WATA}{Wandering Tattler.}
#'   \item{GRYE}{Greater Yellowlegs.}
#'   \item{WILL}{Willet.}
#'   \item{LEYE}{Lesser Yellowlegs.}
#'   \item{UPSA}{Upland Sandpiper.}
#'   \item{WHIM}{Whimbrel.}
#'   \item{LBCU}{Long-billed Curlew.}
#'   \item{HUGO}{Hudsonian Godwit.}
#'   \item{MAGO}{Marbled Godwit.}
#'   \item{RUTU}{Ruddy Turnstone.}
#'   \item{SURF}{Surfbird.}
#'   \item{REKN}{Red Knot.}
#'   \item{SAND}{Sanderling.}
#'   \item{SESA}{Semipalmated Sandpiper.}
#'   \item{LESA}{Least Sandpiper.}
#'   \item{WRSA}{White-rumped Sandpiper.}
#'   \item{BASA}{Baird's Sandpiper.}
#'   \item{PESA}{Pectoral Sandpiper.}
#'   \item{PUSA}{Purple Sandpiper.}
#'   \item{DUNL}{Dunlin.}
#'   \item{STSA}{Stilt Sandpiper.}
#'   \item{BBSA}{Buff-breasted Sandpiper.}
#'   \item{SBDO}{Short-billed Dowitcher.}
#'   \item{LBDO}{Long-billed Dowitcher.}
#'   \item{COSN}{Wilson's Snipe.}
#'   \item{AMWO}{American Woodcock.}
#'   \item{WIPH}{Wilson's Phalarope.}
#'   \item{RNPH}{Red-necked Phalarope.}
#'   \item{REPH}{Red Phalarope.}
#'   \item{SAGU}{Sabine's Gull.}
#'   \item{BOGU}{Bonaparte's Gull.}
#'   \item{BHGU}{Black-headed Gull.}
#'   \item{LIGU}{Little Gull.}
#'   \item{FRGU}{Franklin's Gull.}
#'   \item{MEGU}{Mew Gull.}
#'   \item{RBGU}{Ring-billed Gull.}
#'   \item{CAGU}{California Gull.}
#'   \item{HERG}{Herring Gull.}
#'   \item{GLGU}{Glaucous Gull.}
#'   \item{GBBG}{Great Black-backed Gull.}
#'   \item{CATE}{Caspian Tern.}
#'   \item{BLTE}{Black Tern.}
#'   \item{COTE}{Common Tern.}
#'   \item{ARTE}{Arctic Tern.}
#'   \item{FOTE}{Forster's Tern.}
#'   \item{PAJA}{Parasitic Jaeger.}
#'   \item{LTJA}{Long-tailed Jaeger.}
#'   \item{BLGU}{Black Guillemot.}
#'   \item{RODO}{Rock Pigeon.}
#'   \item{MODO}{Mourning Dove.}
#'   \item{YBCU}{Yellow-billed Cuckoo.}
#'   \item{BBCU}{Black-billed Cuckoo.}
#'   \item{FLOW}{Flammulated Owl.}
#'   \item{EASO}{Eastern Screech-Owl.}
#'   \item{GHOW}{Great Horned Owl.}
#'   \item{SNOW}{Snowy Owl.}
#'   \item{NHOW}{Northern Hawk Owl.}
#'   \item{BUOW}{Burrowing Owl.}
#'   \item{BDOW}{Barred Owl.}
#'   \item{GGOW}{Great Gray Owl.}
#'   \item{LEOW}{Long-eared Owl.}
#'   \item{SEOW}{Short-eared Owl.}
#'   \item{BOOW}{Boreal Owl.}
#'   \item{NSWO}{Northern Saw-whet Owl.}
#'   \item{CONI}{Common Nighthawk.}
#'   \item{CWWI}{Chuck-will's-widow.}
#'   \item{WPWI}{Eastern Whip-poor-will.}
#'   \item{CHSW}{Chimney Swift.}
#'   \item{RTHU}{Ruby-throated Hummingbird.}
#'   \item{CAHU}{Calliope Hummingbird.}
#'   \item{RUHU}{Rufous Hummingbird.}
#'   \item{BEKI}{Belted Kingfisher.}
#'   \item{RHWO}{Red-headed Woodpecker.}
#'   \item{RBWO}{Red-bellied Woodpecker.}
#'   \item{YBSA}{Yellow-bellied Sapsucker.}
#'   \item{RNSA}{Red-naped Sapsucker.}
#'   \item{RBSA}{Red-breasted Sapsucker.}
#'   \item{DOWO}{Downy Woodpecker.}
#'   \item{HAWO}{Hairy Woodpecker.}
#'   \item{ATTW}{American Three-toed Woodpecker.}
#'   \item{BBWO}{Black-backed Woodpecker.}
#'   \item{NOFL}{Northern Flicker.}
#'   \item{PIWO}{Pileated Woodpecker.}
#'   \item{OSFL}{Olive-sided Flycatcher.}
#'   \item{WEWP}{Western Wood-Pewee.}
#'   \item{EAWP}{Eastern Wood-Pewee.}
#'   \item{YBFL}{Yellow-bellied Flycatcher.}
#'   \item{ACFL}{Acadian Flycatcher.}
#'   \item{ALFL}{Alder Flycatcher.}
#'   \item{WIFL}{Willow Flycatcher.}
#'   \item{LEFL}{Least Flycatcher.}
#'   \item{HAFL}{Hammond's Flycatcher.}
#'   \item{DUFL}{Dusky Flycatcher.}
#'   \item{COFL}{Cordilleran Flycatcher.}
#'   \item{EAPH}{Eastern Phoebe.}
#'   \item{SAPH}{Say's Phoebe.}
#'   \item{GCFL}{Great Crested Flycatcher.}
#'   \item{WEKI}{Western Kingbird.}
#'   \item{EAKI}{Eastern Kingbird.}
#'   \item{LOSH}{Loggerhead Shrike.}
#'   \item{NSHR}{Northern Shrike.}
#'   \item{WEVI}{White-eyed Vireo.}
#'   \item{YTVI}{Yellow-throated Vireo.}
#'   \item{BHVI}{Blue-headed Vireo.}
#'   \item{HUVI}{Hutton's Vireo.}
#'   \item{WAVI}{Warbling Vireo.}
#'   \item{PHVI}{Philadelphia Vireo.}
#'   \item{REVI}{Red-eyed Vireo.}
#'   \item{GRAJ}{Gray Jay.}
#'   \item{STJA}{Steller's Jay.}
#'   \item{BLJA}{Blue Jay.}
#'   \item{CLNU}{Clark's Nutcracker.}
#'   \item{BBMA}{Black-billed Magpie.}
#'   \item{AMCR}{American Crow.}
#'   \item{NOCR}{Northwestern Crow.}
#'   \item{CORA}{Common Raven.}
#'   \item{SKLA}{Sky Lark.}
#'   \item{HOLA}{Horned Lark.}
#'   \item{PUMA}{Purple Martin.}
#'   \item{TRES}{Tree Swallow.}
#'   \item{VGSW}{Violet-green Swallow.}
#'   \item{NRWS}{Northern Rough-winged Swallow.}
#'   \item{BANS}{Bank Swallow.}
#'   \item{CLSW}{Cliff Swallow.}
#'   \item{BARS}{Barn Swallow.}
#'   \item{BCCH}{Black-capped Chickadee.}
#'   \item{MOCH}{Mountain Chickadee.}
#'   \item{CBCH}{Chestnut-backed Chickadee.}
#'   \item{BOCH}{Boreal Chickadee.}
#'   \item{TUTI}{Tufted Titmouse.}
#'   \item{BUSH}{Bushtit.}
#'   \item{RBNU}{Red-breasted Nuthatch.}
#'   \item{WBNU}{White-breasted Nuthatch.}
#'   \item{PYNU}{Pygmy Nuthatch.}
#'   \item{BRCR}{Brown Creeper.}
#'   \item{ROWR}{Rock Wren.}
#'   \item{CANW}{Canyon Wren.}
#'   \item{CARW}{Carolina Wren.}
#'   \item{BEWR}{Bewick's Wren.}
#'   \item{HOWR}{House Wren.}
#'   \item{WIWR}{Winter Wren.}
#'   \item{SEWR}{Sedge Wren.}
#'   \item{MAWR}{Marsh Wren.}
#'   \item{BGGN}{Blue-gray Gnatcatcher.}
#'   \item{AMDI}{American Dipper.}
#'   \item{GCKI}{Golden-crowned Kinglet.}
#'   \item{RCKI}{Ruby-crowned Kinglet.}
#'   \item{NOWH}{Northern Wheatear.}
#'   \item{EABL}{Eastern Bluebird.}
#'   \item{WEBL}{Western Bluebird.}
#'   \item{MOBL}{Mountain Bluebird.}
#'   \item{TOSO}{Townsend's Solitaire.}
#'   \item{VEER}{Veery.}
#'   \item{GCTH}{Gray-cheeked Thrush.}
#'   \item{BITH}{Bicknell's Thrush.}
#'   \item{SWTH}{Swainson's Thrush.}
#'   \item{HETH}{Hermit Thrush.}
#'   \item{WOTH}{Wood Thrush.}
#'   \item{AMRO}{American Robin.}
#'   \item{VATH}{Varied Thrush.}
#'   \item{GRCA}{Gray Catbird.}
#'   \item{NOMO}{Northern Mockingbird.}
#'   \item{BRTH}{Brown Thrasher.}
#'   \item{EUST}{European Starling.}
#'   \item{AMPI}{American Pipit.}
#'   \item{SPPI}{Sprague's Pipit.}
#'   \item{BOWA}{Bohemian Waxwing.}
#'   \item{CEDW}{Cedar Waxwing.}
#'   \item{LALO}{Lapland Longspur.}
#'   \item{CCLO}{Chestnut-collared Longspur.}
#'   \item{SMLO}{Smith's Longspur.}
#'   \item{MCLO}{McCown's Longspur.}
#'   \item{SNBU}{Snow Bunting.}
#'   \item{OVEN}{Ovenbird.}
#'   \item{LOWA}{Louisiana Waterthrush.}
#'   \item{NOWA}{Northern Waterthrush.}
#'   \item{GWWA}{Golden-winged Warbler.}
#'   \item{BWWA}{Blue-winged Warbler.}
#'   \item{BAWW}{Black-and-white Warbler.}
#'   \item{PROW}{Prothonotary Warbler.}
#'   \item{TEWA}{Tennessee Warbler.}
#'   \item{OCWA}{Orange-crowned Warbler.}
#'   \item{NAWA}{Nashville Warbler.}
#'   \item{CONW}{Connecticut Warbler.}
#'   \item{MGWA}{MacGillivray's Warbler.}
#'   \item{MOWA}{Mourning Warbler.}
#'   \item{COYE}{Common Yellowthroat.}
#'   \item{HOWA}{Hooded Warbler.}
#'   \item{AMRE}{American Redstart.}
#'   \item{CMWA}{Cape May Warbler.}
#'   \item{CERW}{Cerulean Warbler.}
#'   \item{NOPA}{Northern Parula.}
#'   \item{MAWA}{Magnolia Warbler.}
#'   \item{BBWA}{Bay-breasted Warbler.}
#'   \item{BLBW}{Blackburnian Warbler.}
#'   \item{YWAR}{Yellow Warbler.}
#'   \item{CSWA}{Chestnut-sided Warbler.}
#'   \item{BLPW}{Blackpoll Warbler.}
#'   \item{BTBW}{Black-throated Blue Warbler.}
#'   \item{PAWA}{Palm Warbler.}
#'   \item{PIWA}{Pine Warbler.}
#'   \item{YRWA}{Yellow-rumped Warbler.}
#'   \item{PRAW}{Prairie Warbler.}
#'   \item{BTYW}{Black-throated Gray Warbler.}
#'   \item{TOWA}{Townsend's Warbler.}
#'   \item{BTNW}{Black-throated Green Warbler.}
#'   \item{CAWA}{Canada Warbler.}
#'   \item{WIWA}{Wilson's Warbler.}
#'   \item{YBCH}{Yellow-breasted Chat.}
#'   \item{SPTO}{Spotted Towhee.}
#'   \item{EATO}{Eastern Towhee.}
#'   \item{ATSP}{American Tree Sparrow.}
#'   \item{CHSP}{Chipping Sparrow.}
#'   \item{CCSP}{Clay-colored Sparrow.}
#'   \item{BRSP}{Brewer's Sparrow.}
#'   \item{FISP}{Field Sparrow.}
#'   \item{VESP}{Vesper Sparrow.}
#'   \item{LASP}{Lark Sparrow.}
#'   \item{LARB}{Lark Bunting.}
#'   \item{SAVS}{Savannah Sparrow.}
#'   \item{GRSP}{Grasshopper Sparrow.}
#'   \item{BAIS}{Baird's Sparrow.}
#'   \item{HESP}{Henslow's Sparrow.}
#'   \item{LCSP}{Le Conte's Sparrow.}
#'   \item{NSTS}{Nelson's Sparrow.}
#'   \item{FOSP}{Fox Sparrow.}
#'   \item{SOSP}{Song Sparrow.}
#'   \item{LISP}{Lincoln's Sparrow.}
#'   \item{SWSP}{Swamp Sparrow.}
#'   \item{WTSP}{White-throated Sparrow.}
#'   \item{HASP}{Harris's Sparrow.}
#'   \item{WCSP}{White-crowned Sparrow.}
#'   \item{GCSP}{Golden-crowned Sparrow.}
#'   \item{DEJU}{Dark-eyed Junco.}
#'   \item{SCTA}{Scarlet Tanager.}
#'   \item{WETA}{Western Tanager.}
#'   \item{NOCA}{Northern Cardinal.}
#'   \item{RBGR}{Rose-breasted Grosbeak.}
#'   \item{BHGR}{Black-headed Grosbeak.}
#'   \item{LAZB}{Lazuli Bunting.}
#'   \item{INBU}{Indigo Bunting.}
#'   \item{DICK}{Dickcissel.}
#'   \item{BOBO}{Bobolink.}
#'   \item{RWBL}{Red-winged Blackbird.}
#'   \item{EAME}{Eastern Meadowlark.}
#'   \item{WEME}{Western Meadowlark.}
#'   \item{YHBL}{Yellow-headed Blackbird.}
#'   \item{RUBL}{Rusty Blackbird.}
#'   \item{BRBL}{Brewer's Blackbird.}
#'   \item{COGR}{Common Grackle.}
#'   \item{BHCO}{Brown-headed Cowbird.}
#'   \item{OROR}{Orchard Oriole.}
#'   \item{BUOR}{Bullock's Oriole.}
#'   \item{BAOR}{Baltimore Oriole.}
#'   \item{GCRF}{Gray-crowned Rosy-Finch.}
#'   \item{PIGR}{Pine Grosbeak.}
#'   \item{PUFI}{Purple Finch.}
#'   \item{CAFI}{Cassin's Finch.}
#'   \item{HOFI}{House Finch.}
#'   \item{RECR}{Red Crossbill.}
#'   \item{WWCR}{White-winged Crossbill.}
#'   \item{CORE}{Common Redpoll.}
#'   \item{HORE}{Hoary Redpoll.}
#'   \item{PISI}{Pine Siskin.}
#'   \item{AMGO}{American Goldfinch.}
#'   \item{EVGR}{Evening Grosbeak.}
#'   \item{HOSP}{House Sparrow.}
#'   \item{HADU}{Harlequin Duck.}
#'   \item{GRAP}{Gray Partridge.}
#'   \item{RNEP}{Ring-necked Pheasant.}
#'   \item{LESP}{Leach's Storm-Petrel.}
#'   \item{BANO}{Barn Owl.}
#'   \item{GFLY}{Gray Flycatcher.}
#'   \item{EYWA}{Eastern Yellow Wagtail.}
#' }
#' @references Ridgely, R.S., T.F. Allnutt, T. Brooks, D.K. McNicol, D.W.
#' Mehlman, B.E. Young and J.R. Zook. 2003. Digital Distribution Maps of the
#' Birds of the Western Hemisphere, version 1.0. NatureServe, Arlington,
#' Virginia, USA.
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533.
#' @source Intersection of the range maps of NatureServe (Ridgely et al. 2003)
#' with the ecodistricts, made for Rousseu and Drolet (2017).
#' @seealso [ecodistrictscsv], [birdgroupings], [predictions]
#' @examples
#' # number of ecodistricts in the range of the American Robin
#' sum(rNest::specodistricts$AMRO)
#'
#' # species breeding in ecodistrict 431
#' range431 <- rNest::specodistricts |> subset(ecodis == 431, -ecodis)
#' names(range431)[unlist(range431)]
"specodistricts"
