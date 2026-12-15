test_that("chronology() matches the dates stored in nestwatch", {
  # nests without eggs or young are checked separately below
  for (i in unique(nw$nest_id[!is.na(nw$initiation)])) {
    y <- nw[nw$nest_id == i, ]
    ans <- chronology(y, nparam = np)
    expect_equal(ans[[1]], as.Date(y$initiation[1]), info = i)
    expect_equal(ans[[2]], as.Date(y$fledging[1]), info = i)
  }
})

test_that("chronology() returns NA dates for nests without eggs or young", {
  y <- nw[nw$nest_id == 102658, ]
  ans <- chronology(y, nparam = np)
  expect_true(is.na(ans[[1]]))
  expect_true(is.na(ans[[2]]))
})

test_that("chronology(test = TRUE) returns the day-by-day stages", {
  ans <- chronology(nw[nw$nest_id == 43359, ], nparam = np, test = TRUE)
  expect_s3_class(ans, "data.frame")
  expect_true(all(c("date", "STAGE", "nest_param") %in% names(ans)))
  expect_true("laying" %in% ans$STAGE)
})

test_that("chronology() takes the bundled parameters when nparam is NULL", {
  y <- nw[nw$nest_id == 43359, ]
  expect_equal(chronology(y), chronology(y, nparam = np))
})

test_that("chronology() gives the same result for a tibble", {
  y <- nw[nw$nest_id == 43359, ]
  expect_equal(
    chronology(tibble::as_tibble(y), nparam = np),
    chronology(y, nparam = np)
  )
})

test_that("chronology() does not depend on the order of the visits", {
  y <- nw[nw$nest_id == 65064, ]
  expect_equal(
    chronology(y[rev(seq_len(nrow(y))), ], nparam = np),
    chronology(y, nparam = np)
  )
})

test_that("chronology() uses the nesting parameters found in dat", {
  y <- nw[nw$nest_id == 43359, ]
  pars <- c("clutch", "cmin", "cmax", "incub", "start", "rearing", "laying")
  y <- cbind(y, np[match(y$species_code, np$species_code), pars])
  # nparam is not looked at: it has no species
  expect_equal(
    chronology(y, nparam = np[0, ]),
    chronology(y[setdiff(names(y), pars)], nparam = np)
  )
})

test_that("chronology() follows the parameters of a simple nest", {
  # 4 eggs laid from June 1 to 4, incubated from the last egg for 13 days,
  # and young that stay 14 days. Seen on the first and last eggs.
  params <- data.frame(
    sp = "PASS",
    species_code = "PASS",
    clutch = 4,
    cmin = 2,
    cmax = 6,
    laying = 1,
    incub = 13,
    start = 999,
    rearing = 14
  )
  y <- data.frame(
    nest_id = 1,
    species_code = "PASS",
    visit_id = 1:2,
    date = c("2010-06-01", "2010-06-04"),
    eggs = c(1L, 4L),
    young = 0L,
    status_code = NA
  )
  ans <- chronology(y, nparam = params, details = TRUE)
  expect_equal(
    range(ans),
    as.Date(c("2010-06-01", "2010-06-30")),
    ignore_attr = TRUE
  )
  expect_equal(
    c(table(names(ans))[c("laying", "incubation", "young")]),
    c(laying = 3, incubation = 13, young = 14)
  )
})

test_that("chronology() takes rel.flex = NULL for a proportional adjustment", {
  syn <- read_synthetic(test_path("fixtures"))
  dates <- function(x, rel.flex) {
    chronology(x, nparam = syn$params, details = TRUE, rel.flex = rel.flex)
  }
  differ <- FALSE
  for (x in syn$nests[seq(1, length(syn$nests), by = 4)]) {
    expect_equal(dates(x, NULL), dates(x, FALSE), info = x$nest_id[1])
    differ <- differ || !identical(dates(x, NULL), dates(x, c(0, 0)))
  }
  # rel.flex matters for some of these nests
  expect_true(differ)
})

# An egg, then young only, with a laying code on the first visit with young.
fresh_young <- data.frame(
  nest_id = 1,
  species_code = "SOLO",
  visit_id = 1:4,
  date = as.Date("2010-06-01") + c(0, 36, 37, 61),
  eggs = c(0L, 1L, 0L, 0L),
  young = c(0L, 0L, 1L, 2L),
  status_code = c("AB", NA, "FR", NA)
)

test_that("chronology() warns when it ignores a laying code without eggs", {
  params <- read_synthetic(test_path("fixtures"))$params
  no_code <- fresh_young
  no_code$status_code[3] <- NA
  for (args in list(list(), list(details = TRUE), list(test = TRUE))) {
    run <- function(x) do.call(chronology, c(list(x, nparam = params), args))
    expect_warning(ans <- run(fresh_young), class = "rNest_laying_code")
    expect_no_warning(expected <- run(no_code))
    expect_equal(ans, expected)
  }
})

test_that("chronology() keeps laying codes without eggs that do no harm", {
  # ignoring the code would move the dates of this nest
  params <- read_synthetic(test_path("fixtures"))$params
  y <- data.frame(
    nest_id = 1,
    species_code = "PASS",
    visit_id = 1:5,
    date = as.Date("2010-06-01") + c(0, 1, 11, 25, 40),
    eggs = c(3L, 0L, 1L, 0L, 0L),
    young = c(0L, 2L, 1L, 1L, 2L),
    status_code = c(NA, "FR", "AB", NA, NA)
  )
  expect_no_warning(ans <- chronology(y, nparam = params))
  expect_equal(ans[[1]], as.Date("2010-05-28"))
})
