# Builds the synthetic nests used by test-synthetic-nests.R:
#
# * synthetic_params.csv: nesting parameters of made-up species;
# * synthetic_nests.csv: visits to made-up nests (one row per visit).
#
# Only the inputs are built here. The results expected for them are recorded
# by record-synthetic-results.R.
#
# Run from the root of the package:
#   Rscript tests/testthat/fixtures/make-synthetic-nests.R

out <- file.path("tests", "testthat", "fixtures")

# The species of rNest::nesting_parameters_subset all have start = 999 and
# laying = 1. These cover the other cases: start on the last egg (999), on the
# one before (998) or on the nth egg; one or two days between eggs; precocial
# species (rearing = 1); a single egg; and missing parameters.
params <- read.csv(
  text = "
species_code,clutch,cmin,cmax,laying,incub,start,rearing
PASS,4,2,6,1,13,999,14
PENU,5,3,7,1,12,998,16
RAPT,3,2,4,2,34,1,45
DUCK,10,5,15,1,26,999,1
SOLO,1,1,1,1,40,1,50
GULL,4,3,5,2,18,2,25
NOCL,NA,NA,NA,NA,NA,NA,NA
NOIN,4,2,6,1,NA,999,14
",
  stringsAsFactors = FALSE
)
params$sp <- params$species_code

codes <- list(
  nest = c("AB", "NC", "N1"),
  laying = "FR",
  hatch = c("HA", "PI"),
  fledge = c("RF", "SL", "YC")
)

pick <- function(x, n = 1, ...) x[sample.int(length(x), n, ...)]

# Visits to a nest that follows the parameters of its species, give or take a
# few days. `noise` is the probability of each departure from a clean record;
# `shift` gives the days that can be added to the incubation and the rearing.
sim_nest <- function(p, noise, shift = -2:2) {
  clutch <- max(1, pick(p$cmin:p$cmax))
  first <- as.Date("2010-04-25") + sample.int(40, 1)
  start <- switch(
    as.character(p$start),
    "999" = clutch,
    "998" = max(1, clutch - 1),
    min(p$start, clutch)
  )
  laid <- first + (seq_len(clutch) - 1) * p$laying
  hatch <- max(
    laid[start] + p$incub + pick(shift),
    laid[clutch] + 1
  )
  fledge <- hatch + max(1, p$rearing + pick(shift))

  n <- sample.int(6, 1)
  window <- seq(first - 6, fledge + 4, by = 1)
  # half of the nests are visited in a short window, as close visits are
  # needed to see the eggs being laid or hatching
  if (runif(1) < 0.5) {
    centre <- pick(c(first + 2, hatch, fledge))
    window <- window[abs(window - centre) <= 7]
  }
  date <- sort(pick(window, min(n, length(window))))

  eggs <- vapply(
    date,
    function(d) {
      if (d < hatch) sum(laid <= d) else 0L
    },
    integer(1)
  )
  young <- ifelse(date >= hatch & date < fledge, clutch, 0L)
  young <- ifelse(young > 1 & runif(length(date)) < noise, young - 1L, young)
  young <- as.integer(young)
  status <- rep(NA_character_, length(date))

  some <- function(w) w & runif(length(w)) < 0.4
  status[some(date < first)] <- pick(codes$nest)
  status[some(eggs > 0 & date <= laid[clutch])] <- codes$laying
  status[some(abs(as.numeric(date - hatch)) <= 1)] <- pick(codes$hatch)
  status[some(date >= fledge)] <- pick(codes$fledge)

  # counts not recorded (-1), or a nest only known to be active (-1, -1)
  miss <- runif(length(date)) < noise
  eggs[miss & eggs > 0] <- -1L
  miss <- runif(length(date)) < noise
  young[miss & young > 0] <- -1L
  act <- runif(length(date)) < noise / 2 & (eggs != 0 | young != 0)
  eggs[act] <- young[act] <- -1L

  data.frame(
    species_code = p$species_code,
    visit_id = seq_along(date),
    date = date,
    eggs = eggs,
    young = young,
    status_code = status
  )
}

# Visits that follow nothing: the counts can contradict each other.
random_nest <- function(p) {
  n <- sample.int(5, 1)
  date <- as.Date("2010-06-01") + sort(sample.int(60, n))
  data.frame(
    species_code = p$species_code,
    visit_id = seq_len(n),
    date = date,
    eggs = pick(c(-1L, 0L, 0L, 1L, 3L, 4L), n, replace = TRUE),
    young = pick(c(-1L, 0L, 0L, 0L, 2L), n, replace = TRUE),
    status_code = pick(c(rep(NA, 12), unlist(codes)), n, replace = TRUE)
  )
}

# The generator is fixed, so that the nests do not depend on the session.
set.seed(
  20261215,
  kind = "Mersenne-Twister",
  normal.kind = "Inversion",
  sample.kind = "Rejection"
)
known <- split(params, params$species_code)[
  c("PASS", "PENU", "RAPT", "DUCK", "SOLO", "GULL")
]
nests <- c(
  lapply(rep(known, each = 10), sim_nest, noise = 0),
  lapply(rep(known, each = 12), sim_nest, noise = 0.3),
  lapply(rep(known, each = 7), random_nest)
)

# Periods much shorter or longer than the parameters say, for rel.flex.
nests <- c(
  nests,
  lapply(rep(known, each = 3), sim_nest, noise = 0, shift = -8:-4),
  lapply(rep(known, each = 5), sim_nest, noise = 0.1, shift = 5:12)
)

# Several visits on the same day, with or without the same visit_id.
same_day <- lapply(rep(known, each = 3), sim_nest, noise = 0.1)
same_day <- lapply(seq_along(same_day), function(i) {
  x <- same_day[[i]]
  k <- sample.int(nrow(x), 1)
  extra <- x[k, ]
  extra$status_code <- pick(c(NA, "FR", "AB", "HA"))
  if (extra$eggs > 1) {
    extra$eggs <- extra$eggs - 1L
  }
  x <- rbind(x[seq_len(k), ], extra, x[seq_len(nrow(x)) > k, ])
  if (i %% 2) {
    x$visit_id <- seq_len(nrow(x))
  }
  x
})

# Fewer eggs than the smallest clutch, seen once or twice, for minclutch. The
# second visit is either during the laying or long after it.
few_eggs <- lapply(known[c("PASS", "PENU", "DUCK", "GULL")], function(p) {
  lapply(list(0, c(0, 1), c(0, 20)), function(days) {
    data.frame(
      species_code = p$species_code,
      visit_id = seq_along(days),
      date = as.Date("2010-06-01") + days,
      eggs = p$cmin - 1L,
      young = 0L,
      status_code = NA
    )
  })
})

# Nests found by running chronology() on thousands of random ones, kept because
# they reach code that the nests above do not. Days are counted from June 1.
cases <- read.table(
  text = "
species | days             | eggs        | young       | status
# the counts do not fit one egg per `laying` days
DUCK    | 1,6,15,19,21     | 1,4,7,9,9   | 0,0,0,0,0   | FR,,,,
GULL    | 3,5,8            | 1,3,3       | 0,0,0       | FR,,
GULL    | -2,5,22,25       | 0,5,0,0     | 0,0,5,5     | AB,FR,,
GULL    | -1,0,1,2,54      | 0,1,2,2,0   | 0,0,0,0,0   | AB,,,FR,RF
# laying, then young before the clutch can be complete
PASS    | 0,1              | 1,0         | 0,4         | ,
PASS    | 0,1,6            | 1,0,0       | 0,4,0       | ,,RF
PASS    | 0,1,40           | 1,0,0       | 0,4,2       | ,,
RAPT    | 0,3,41           | 1,1,0       | 0,0,3       | ,,
# a single egg, fresh or not
SOLO    | 31,32,35,84,85   | 1,0,0,0,0   | 0,1,1,0,0   | FR,,,RF,RF
SOLO    | -2,29,30,31,80   | 0,1,0,0,0   | 0,0,1,1,0   | ,FR,,,RF
SOLO    | 0,36,37,61       | 0,1,0,0     | 0,0,1,2     | AB,,HA,
# a status code of laying with young only: the code is ignored, with a warning
SOLO    | 0,36,37,61       | 0,1,0,0     | 0,0,1,2     | AB,,FR,
# number of eggs unknown, with young long after or soon after
DUCK    | 57,90,105,130    | -1,0,0,0    | 0,2,2,2     | ,,,
GULL    | -8,6,40,67       | 0,-1,-1,0   | 0,0,0,2     | AB,,,
PENU    | -13,28,78,94,106 | 0,-1,0,0,0  | 0,0,2,2,2   | AB,,,,
PENU    | 0,12,18          | -1,-1,0     | 0,0,2       | ,,
PASS    | 1,5,6            | 0,-1,0      | 0,-1,-1     | ,,
RAPT    | -21,24,38,41,52  | 0,-1,-1,-1,0 | 0,0,0,0,0  | AB,,,,RF
# only known to be active
SOLO    | 10               | -1          | -1          |
DUCK    | 27,118           | -1,-1       | -1,-1       | ,
RAPT    | 44,49,64         | -1,-1,-1    | 0,0,-1      | ,,
# no visit before the young
DUCK    | 1,11,12,13,19    | 0,0,0,0,0   | 0,0,2,2,2   | ,,,,
",
  header = TRUE,
  sep = "|",
  strip.white = TRUE,
  colClasses = "character"
)
cases <- lapply(split(cases, seq_len(nrow(cases))), function(x) {
  num <- function(v) as.integer(strsplit(v, ",")[[1]])
  days <- num(x$days)
  status <- strsplit(paste0(x$status, ",end"), ",")[[1]][seq_along(days)]
  data.frame(
    species_code = x$species,
    visit_id = seq_along(days),
    date = as.Date("2010-06-01") + days,
    eggs = num(x$eggs),
    young = num(x$young),
    status_code = ifelse(status == "", NA, status)
  )
})

# Species without (all) parameters, or not in the table.
no_param <- lapply(c("NOCL", "NOIN", "ZZZZ"), function(s) {
  data.frame(
    species_code = s,
    visit_id = 1:2,
    date = as.Date(c("2010-06-01", "2010-06-11")),
    eggs = c(4L, 0L),
    young = c(0L, 4L),
    status_code = NA
  )
})

nests <- c(nests, same_day, do.call(c, unname(few_eggs)), cases, no_param)
nests <- do.call(
  rbind,
  Map(cbind, nest_id = seq_along(nests), nests)
)

write.csv(
  params,
  file.path(out, "synthetic_params.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  nests,
  file.path(out, "synthetic_nests.csv"),
  row.names = FALSE,
  na = ""
)
