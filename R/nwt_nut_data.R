#' Read the breeding dates of birds in the Northwest Territories and Nunavut
#'
#' Read the spreadsheet of Coulton and Robertson (2009), a compilation of
#' published dates of the breeding season of birds (arrival, first egg,
#' hatching, fledging, departure...) in the Northwest Territories, Nunavut and
#' the Yukon. Rousseu and Drolet (2017) added its records of Nunavut to the nest
#' records of Project NestWatch.
#'
#' Each row is a date: one event, for one species, at one place, from one
#' reference. The date often summarizes several nests or birds: it can be the
#' earliest, the average, the median, the peak or the latest date (see
#' `date_type`).
#'
#' The dates are in the sheet `Feuil3` of the workbook, and their place and
#' reference in the sheet `Feuil7`; the two are joined by `ID`. Two dates of
#' `Feuil3` (`ID` 70 and 484) are not in `Feuil7` and are left out. The other
#' sheets are summaries and are not read.
#'
#' @param path Path to the spreadsheet (`.xls`).
#'
#' @return A tibble with one row per date and 22 variables:
#' \describe{
#'   \item{id}{identifier of the date (`ID`).}
#'   \item{species_code}{4-letter species code of [birdgroupings]: the code of
#'     the spreadsheet if it is in [birdgroupings], otherwise the code of the
#'     species with the same English name (e.g. `AMGP` for `AGPL`). `NA` for
#'     groups of species (Shorebird, Goose, Scaup) and for three species that
#'     are not in [birdgroupings] (Yellow Wagtail, Red-throated Pipit and
#'     Solitary Vireo).}
#'   \item{species_code_xls}{species code, as given in the spreadsheet.}
#'   \item{common_name}{English name.}
#'   \item{group}{group of species (e.g. `"Waterfowl"`, `"Shorebirds"`).}
#'   \item{territory}{territory: `"NT"`, `"NU"`, `"YT"`, or `"AA"` for the
#'     Arctic as a whole (e.g. Beaufort Sea Area).}
#'   \item{place}{name of the place. There are no coordinates.}
#'   \item{ecozone}{ecozone of the place.}
#'   \item{ecoprovince}{ecoprovince of the place.}
#'   \item{event}{code of the event: `AO` (adult observed), `AR` (arrival),
#'     `DE` (departure), `FE` (first egg laid), `FL` (fledging), `HA`
#'     (hatching), `IN` (incubation), `LN` (leaving the nesting area), `MO`
#'     (moult), `NO` (nest observed) or `YO` (young observed).}
#'   \item{event_type}{name of the event (e.g. `"First Egg Layed Date"`).}
#'   \item{date_type}{what the date is: `"Earliest"`, `"Average"`,
#'     `"Median"`, `"Peak"`, `"Latest"` or `"General"`.}
#'   \item{years}{year or range of years of the observations, as given (e.g.
#'     `"1960-1966"`); `"1111"` when unknown.}
#'   \item{year}{year of the date, the one `day_of_year` was computed for. `NA`
#'     when the spreadsheet gives 1111, which stands for an unknown year or a
#'     range of years. For 23 dates, `years` gives another single year.}
#'   \item{month}{month of the date.}
#'   \item{day}{day of the month of the date.}
#'   \item{day_of_year}{day of the year of the date (`Julian Date`).}
#'   \item{implied_date, calculated_date}{flags of the spreadsheet, not
#'     documented. The notes of some dates say that they were inferred from
#'     another event (e.g. a hatching date from young seen).}
#'   \item{reference_id}{identifier of the reference.}
#'   \item{reference}{short citation of the reference (e.g. `"Barry 1967"`).}
#'   \item{notes}{notes, mostly empty.}
#' }
#'
#' @references Coulton, D.W. and M.W. Robertson. 2009. Periods related to the
#' breeding season of migratory birds in the Northwest Territories and Nunavut.
#' Canadian Wildlife Service, Environment Canada, Prairie and Northern Region,
#' unpublished report, 20 p.
#'
#' Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#' Canadian Wildlife Service, Technical Report Series No. 533, Environment and
#' Climate Change Canada, \enc{Québec}{Quebec} Region, \enc{Québec}{Quebec}, Canada, xxii + 314 p.
#' <https://publications.gc.ca/site/eng/9.843360/publication.html>
#'
#' @seealso [nestwatch], [chronology()]
#' @export
#' @examples
#' \dontrun{
#' north <- read_nwt_nut_data("nestwatch_nunavut_nwt.xls")
#' # first eggs laid in Nunavut
#' north[north$territory == "NU" & north$event == "FE", ]
#' }
read_nwt_nut_data <- function(path) {
  rlang::check_installed("readxl", reason = "to read the spreadsheet.")

  dates <- readxl::read_excel(path, sheet = "Feuil3") |>
    dplyr::select(
      id = "ID",
      species_code_xls = "Species",
      common_name = "CommonName",
      years = "Year(s)",
      event = "Observation Type",
      date = "Date",
      day_of_year = "Julian Date",
      implied_date = "Implied Date",
      calculated_date = "Calculated Date",
      reference_id = "Reference ID",
      notes = "Notes"
    )
  places <- readxl::read_excel(path, sheet = "Feuil7") |>
    dplyr::select(
      id = "ID",
      group = "Group",
      territory = "Territory Code",
      place = "Geographic Location",
      ecozone = "Ecozone",
      ecoprovince = "Ecoprovince",
      event_type = "Observation Type",
      date_type = "Date Type",
      reference = "Reference Citation"
    )

  # Dates are text, with French month names (e.g. "1981-juin-12").
  months <- c(
    "janv", "f\u00E9vr", "mars", "avr", "mai", "juin",
    "juil", "ao\u00FBt", "sept", "oct", "nov", "d\u00E9c"
  )
  # English names are compared without case, spaces or punctuation.
  plain <- function(x) gsub("[^a-z]", "", tolower(x))
  codes <- rNest::birdgroupings$Species_ID
  names_en <- rNest::birdgroupings$English_Name

  out <- dates |>
    dplyr::inner_join(places, by = "id", relationship = "one-to-one") |>
    dplyr::mutate(
      species_code = ifelse(
        .data$species_code_xls %in% codes,
        .data$species_code_xls,
        codes[match(plain(.data$common_name), plain(names_en))]
      ),
      year = as.integer(sub("-.*", "", .data$date)),
      year = ifelse(.data$year == 1111L, NA_integer_, .data$year),
      month = match(sub("^[0-9]+-([^-]+)-.*", "\\1", .data$date), months),
      day = as.integer(sub(".*-", "", .data$date)),
      dplyr::across(c("id", "day_of_year", "reference_id"), as.integer)
    ) |>
    dplyr::select(
      "id", "species_code", "species_code_xls", "common_name", "group",
      "territory", "place", "ecozone", "ecoprovince", "event", "event_type",
      "date_type", "years", "year", "month", "day", "day_of_year",
      "implied_date", "calculated_date", "reference_id", "reference", "notes"
    )

  if (anyNA(out$month) || anyNA(out$day)) {
    cli::cli_warn(
      "{sum(is.na(out$month) | is.na(out$day))} date{?s} could not be read."
    )
  }
  out
}
