test_that("active.nest() gives the same dates as the precalculated data", {
  calc <- active.nest(nw, nparam = np, progress = FALSE)
  prec <- active.nest(nw, nparam = np, useprecalc = TRUE, progress = FALSE)
  expect_equal(nrow(calc), length(unique(nw$nest_id)))
  expect_equal(calc$id, prec$id)
  expect_equal(calc$initiation, as.Date(prec$initiation))
  expect_equal(calc$fledging, as.Date(prec$fledging))
  expect_equal(as.numeric(calc$len_active), as.numeric(prec$len_active))
})

test_that("active.nest() filters by species and year", {
  ans <- active.nest(
    nw,
    sp = "AMRO",
    year = 1999,
    nparam = np,
    progress = FALSE
  )
  expect_equal(unique(ans$sp), "AMRO")
  expect_equal(format(ans$initiation, "%Y"), "1999")
})

test_that("active.nest() fails on unknown species", {
  expect_error(
    active.nest(nw, sp = "ZZZZ", nparam = np, progress = FALSE),
    "No nests found"
  )
})

# synthetic nests, with the columns active.nest() needs
syn <- read_synthetic(test_path("fixtures"))
syn_visits <- function(ids) {
  d <- do.call(rbind, syn$nests[as.character(ids)])
  d[c("stage_code", "warning")] <- NA_character_
  d[c("lat", "lon", "len_active", "span_error")] <- NA_real_
  d[c("initiation", "fledging")] <- NA_character_
  d
}
last <- length(syn$nests) # the last 3 nests have no or incomplete parameters

test_that("active.nest() gives the results of chronology() for each nest", {
  ids <- seq(1, last - 3, by = 12)
  ans <- active.nest(syn_visits(ids), nparam = syn$params, progress = FALSE)
  one <- do.call(rbind, lapply(syn$nests[ids], syn_dates, syn$params))
  expect_equal(ans$id, ids)
  expect_equal(as.character(ans$initiation), one$initiation)
  expect_equal(as.character(ans$fledging), one$fledging)
  expect_equal(ans$warning, one$warning)
  expect_equal(as.numeric(ans$len_active), one$len_active)
  expect_equal(as.numeric(ans$span_error), one$span_error)
})

test_that("active.nest() passes its other arguments to chronology()", {
  exp <- read.csv(
    test_path("fixtures", "synthetic_dates.csv"),
    na.strings = ""
  )
  exp <- exp[exp$scenario == "minclutch_false", ]
  ans <- active.nest(
    syn_visits(exp$nest_id),
    nparam = syn$params,
    minclutch = FALSE,
    progress = FALSE
  )
  expect_equal(as.character(ans$initiation), exp$initiation)
})

test_that("active.nest() drops the nests without nesting parameters", {
  d <- syn_visits(c(1, last - 2:0))
  expect_warning(
    expect_warning(
      ans <- active.nest(d, nparam = syn$params, progress = FALSE),
      "Species not found in the nesting parameters: ZZZZ"
    ),
    "Missing nesting information for the following species: NOCL NOIN"
  )
  expect_equal(ans$id, 1)
  expect_error(
    suppressWarnings(
      active.nest(syn_visits(last), nparam = syn$params, progress = FALSE)
    ),
    "No species found in the nesting parameters"
  )
})

test_that("active.nest() warns about the species without nests", {
  expect_warning(
    expect_warning(
      ans <- active.nest(
        nw,
        sp = c("AMRO", "ZZZZ"),
        nparam = np,
        progress = FALSE
      ),
      "not found in the database: ZZZZ"
    ),
    "not found in the database for those years: ZZZZ"
  )
  expect_equal(unique(ans$sp), "AMRO")
})

test_that("active.nest() fails when there are no nests for the years", {
  expect_error(
    active.nest(nw, year = 1800, nparam = np, progress = FALSE),
    "No nests found for those years"
  )
})

test_that("active.nest() pools species into groups", {
  groups <- list(b = "MAWR", a = c("AMRO", "WAVI"))
  ans <- active.nest(nw, spgroup = groups, nparam = np, progress = FALSE)
  n <- table(unique(nw[c("nest_id", "species_code")])$species_code)
  # in the order of the groups
  expect_equal(
    ans$sp,
    rep(c("b", "a"), c(n[["MAWR"]], n[["AMRO"]] + n[["WAVI"]]))
  )
  # a species in two groups is counted in both
  groups$b <- c("MAWR", "AMRO")
  ans <- active.nest(nw, spgroup = groups, nparam = np, progress = FALSE)
  expect_equal(sum(ans$sp == "b"), n[["MAWR"]] + n[["AMRO"]])
  expect_equal(sum(ans$sp == "a"), n[["AMRO"]] + n[["WAVI"]])
})

test_that("active.nest() reports the nests that fail", {
  local_mocked_bindings(chronology = function(...) stop("boom"))
  d <- nw[nw$nest_id == 43359, ]
  ans <- active.nest(d, nparam = np, progress = FALSE)
  expect_true(is.na(ans$initiation))
  expect_equal(ans$warning, "nest generated an error message")
  expect_output(
    expect_error(
      active.nest(d, nparam = np, error = TRUE, progress = FALSE),
      "boom"
    ),
    "nest_id 43359"
  )
})

test_that("active.nest() reports laying codes without eggs, with the dates", {
  syn <- read_synthetic(test_path("fixtures"))
  bad <- data.frame(
    nest_id = 1,
    species_code = "SOLO",
    visit_id = 1:4,
    date = as.Date("2010-06-01") + c(0, 36, 37, 61),
    eggs = c(0L, 1L, 0L, 0L),
    young = c(0L, 0L, 1L, 2L),
    status_code = c("AB", NA, "FR", NA)
  )
  good <- transform(bad, nest_id = 2, status_code = c("AB", NA, NA, NA))
  d <- rbind(bad, good)
  d[c("lat", "lon", "len_active", "span_error")] <- NA_real_
  d[c(
    "stage_code",
    "region",
    "initiation",
    "fledging",
    "warning"
  )] <- NA_character_
  expect_no_warning(
    ans <- active.nest(d, nparam = syn$params, progress = FALSE)
  )
  expect_equal(ans$warning, c("laying code without eggs (ignored)", NA))
  expect_false(anyNA(ans$initiation))
  expect_equal(ans$initiation[1], ans$initiation[2])
  expect_equal(ans$fledging[1], ans$fledging[2])
  expect_type(ans$len_active, "double")
})
