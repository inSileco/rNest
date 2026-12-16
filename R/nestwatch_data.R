#' Combine the files of a Project NestWatch export
#'
#' Read the three files of an export of the Project NestWatch database (Birds
#' Canada) and combine them in one table, with one row per visit and status
#' code, as in [nestwatch].
#'
#' An export is made of three files:
#' * `*data.csv`: the visits, one row per visit (date, counts of eggs and
#'   young). The rows with `visit_id` 999 are empty and are left out.
#' * `*status.csv`: the status codes of the visits, one row per code, without
#'   column names. The codes of visit 999 are left out, as are duplicated
#'   codes.
#' * `*header.txt`: the nest records, one row per nest (species, year,
#'   location). The file is not valid CSV (unescaped quotes and line breaks
#'   inside fields), so it is rebuilt record by record before it is read.
#'
#' @param path_data Path to the visits file, ending in `data.csv`.
#' @param path_header,path_status Paths to the nest records and to the status
#' codes. By default, `path_data` with `data.csv` replaced by `header.txt` and
#' `status.csv`.
#' @param nests_without_visits If `TRUE`, the nest records without visits are
#' kept, with one row whose visit columns are `NA`. They are left out by
#' default.
#'
#' @return A tibble, ordered by `nest_id` and `visit_id`, with the columns of
#' the visits file, then `status_code`, then the columns of the nest records. A
#' visit with two status codes has two rows; a visit without one has a single
#' row where `status_code` is `NA` (the string `"NA"` is a status code). Empty
#' fields are `NA`, except missing coordinates, which are 0 in the export.
#'
#' @keywords internal
#' @examples
#' \dontrun{
#' nests <- combine_nestwatch_data("nestwatch_2013_data.csv")
#' }
combine_nestwatch_data <- function(
  path_data,
  path_header = NULL,
  path_status = NULL,
  nests_without_visits = FALSE
) {
  if (
    (is.null(path_header) || is.null(path_status)) &&
      !grepl("data\\.csv$", path_data)
  ) {
    cli::cli_abort(
      "{.arg path_data} does not end in {.val data.csv}: give \\
      {.arg path_header} and {.arg path_status}."
    )
  }
  if (is.null(path_header)) {
    path_header <- stringr::str_replace(path_data, "data\\.csv$", "header.txt")
    cli::cli_alert_info("Setting {.arg path_header} to {.file {path_header}}.")
  }
  if (is.null(path_status)) {
    path_status <- stringr::str_replace(path_data, "data\\.csv$", "status.csv")
    cli::cli_alert_info("Setting {.arg path_status} to {.file {path_status}}.")
  }

  cli::cli_progress_step("Reading the visits")
  visits <- readr::read_csv(
    path_data,
    na = "",
    col_types = readr::cols(.default = "i", time = "d"),
    progress = FALSE
  ) |>
    dplyr::filter(.data$visit_id != 999)

  cli::cli_progress_step("Reading the status codes")
  status <- readr::read_csv(
    path_status,
    col_names = c("nest_id", "visit_id", "status_code"),
    col_types = "iic",
    na = "", # not "NA": it is a status code
    progress = FALSE
  ) |>
    dplyr::filter(.data$visit_id != 999, !is.na(.data$status_code)) |>
    dplyr::distinct()

  # not readr::read_csv(): see read_nestwatch_header()
  cli::cli_progress_step("Reading the nest records")
  nests <- read_nestwatch_header(path_header)

  cli::cli_progress_step("Combining the files")
  join_nests <- if (nests_without_visits) {
    dplyr::full_join
  } else {
    dplyr::left_join
  }
  out <- visits |>
    dplyr::left_join(
      status,
      by = c("nest_id", "visit_id"),
      relationship = "one-to-many"
    ) |>
    join_nests(nests, by = "nest_id", relationship = "many-to-one") |>
    dplyr::arrange(.data$nest_id, .data$visit_id)
  cli::cli_progress_done()

  out
}


read_nwt_nut_data <- function(path_data) {

}




# Read the header file of a NestWatch export: one row per nest. Empty fields are
# NA. nest_id, year, the coordinates and the UTM columns are numbers (the file
# uses a decimal comma, e.g. "44,49055481"); the other columns are text. Missing
# coordinates are 0 in the file (",00000000"), and are left as 0.
#
# The file is not valid CSV, so read.csv(), read.delim() and readr::read_csv()
# misread it. Every field is quoted, but the quotes inside a field are not
# escaped (e.g. "east of "A" line"): the reader goes out of step with the
# quotes, then swallows or shifts records. On the export of January 2013,
# read.csv() gives 190,844 rows instead of 319,262, and readr::read_csv() loses
# 7 nests and shifts the coordinates of 98 others. Turning quoting off
# (`quote = ""`) does not help: the commas inside fields (decimal commas, place
# names) split them, and the line breaks inside fields (7,355 records) split
# the records.
#
# So the records are first rebuilt without relying on quotes: a record starts
# on a line that begins with `"<digits>","` and follows a line that ends with a
# quote. Line breaks inside a field become spaces. Once the outer quotes are
# removed, the separator is `","`, which never occurs inside a field. On the
# 2013 export, this gives the 319,262 records with the 23 fields of the header
# row, and no parsing problem.
read_nestwatch_header <- function(path) {
  lines <- iconv(readLines(path, warn = FALSE), "latin1", "UTF-8")
  starts <- grepl("^\"[0-9]+\",\"", lines) &
    c(TRUE, grepl("\"\\s*$", lines)[-length(lines)])
  starts[1] <- TRUE # row of column names
  records <- vapply(split(lines, cumsum(starts)), paste, "", collapse = " ")
  records <- sub("^\"", "", sub("\"\\s*$", "", records))
  readr::read_delim(
    I(paste(records, collapse = "\n")),
    delim = "\",\"",
    quote = "",
    na = "", # not "NA": some names are "NA"
    locale = readr::locale(decimal_mark = ","),
    col_types = readr::cols(
      .default = "c",
      nest_id = "i",
      year = "i",
      latitude = "d",
      longitude = "d",
      utm_zone = "i",
      utm_easting = "d",
      utm_northing = "d"
    ),
    trim_ws = FALSE,
    progress = FALSE
  )
}
