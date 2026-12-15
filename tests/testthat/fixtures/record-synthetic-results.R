# Records what chronology() gives for the synthetic nests, the results that
# test-synthetic-nests.R expects:
#
# * synthetic_dates.csv: the dates of every nest with the default arguments,
#   and, for other arguments, of up to 25 nests for which they matter;
# * synthetic_stages.rds: for one nest in six, the output with details = TRUE
#   and with test = TRUE.
#
# These are the results of the code as it was on 2026-12-15, not results known
# to be right: the tests show that a change keeps them. Run this script only
# when results are meant to change, and review the diff of synthetic_dates.csv.
#
# Run from the root of the package:
#   Rscript tests/testthat/fixtures/record-synthetic-results.R

pkgload::load_all(".", quiet = TRUE)
fixtures <- file.path("tests", "testthat", "fixtures")
source(file.path("tests", "testthat", "helper-synthetic.R"))

syn <- read_synthetic(fixtures)
all_dates <- lapply(names(syn_args), function(s) {
  ans <- lapply(syn$nests, syn_dates, params = syn$params, scenario = s)
  do.call(rbind, ans)
})
names(all_dates) <- names(syn_args)

key <- function(x) do.call(paste, x[names(x) != "scenario"])
dates <- lapply(all_dates, function(x) {
  if (x$scenario[1] == "default") {
    return(x)
  }
  head(x[key(x) != key(all_dates$default), ], 25)
})
write.csv(
  do.call(rbind, dates),
  file.path(fixtures, "synthetic_dates.csv"),
  row.names = FALSE,
  na = ""
)

ids <- names(syn$nests)[seq(1, length(syn$nests), by = 6)]
stages <- lapply(syn$nests[ids], function(x) {
  list(
    details = chronology(x, nparam = syn$params, details = TRUE),
    test = chronology(x, nparam = syn$params, test = TRUE)
  )
})
saveRDS(stages, file.path(fixtures, "synthetic_stages.rds"), version = 2)
