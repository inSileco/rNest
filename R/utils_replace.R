replace_old_species_code  <- function(x, from, to = from) {
  x |>
    dplyr::mutate(
      "{to}" := replace_values(
        "{from}",
        "MYWA" ~ "YRWA",
        "AUWA" ~ "YRWA",
        "ORJU" ~ "DEJU",
        "SCJU" ~ "DEJU",
        "RIPH" ~ "RNEP",
        "GRPA" ~ "GRAP",
        "SOVI" ~ "BHVI",
        "WIFl" ~ "WIFL",
        "YWAG" ~ "EYWA",
        "GRFL" ~ "GFLY",
        "WEFL" ~ "COFL",
        "PSFL" ~ "COFL",
        "PAWR" ~ "WIWR"
      )
    )
}
