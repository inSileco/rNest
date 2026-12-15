# chronology() on synthetic nests: the results are those of the code before it
# was simplified, see fixtures/record-synthetic-results.R.
syn <- read_synthetic(test_path("fixtures"))
syn_expected <- read.csv(
  test_path("fixtures", "synthetic_dates.csv"),
  na.strings = "",
  colClasses = c(
    scenario = "character",
    nest_id = "integer",
    initiation = "character",
    incubation = "character",
    hatching = "character",
    fledging = "character",
    warning = "character",
    len_active = "numeric",
    span_error = "numeric"
  )
)

test_that("every synthetic nest has an expected result", {
  expect_setequal(
    names(syn$nests),
    syn_expected$nest_id[syn_expected$scenario == "default"]
  )
  expect_setequal(names(syn_args), syn_expected$scenario)
})

for (s in names(syn_args)) {
  test_that(paste("chronology() keeps the dates of synthetic nests:", s), {
    expected <- syn_expected[syn_expected$scenario == s, ]
    ans <- lapply(
      syn$nests[as.character(expected$nest_id)],
      syn_dates,
      params = syn$params,
      scenario = s
    )
    expect_equal(do.call(rbind, ans), expected, ignore_attr = "row.names")
  })
}

test_that("chronology() keeps the stages of synthetic nests", {
  stages <- readRDS(test_path("fixtures", "synthetic_stages.rds"))
  for (i in names(stages)) {
    x <- syn$nests[[i]]
    expect_equal(
      chronology(x, nparam = syn$params, details = TRUE),
      stages[[i]]$details,
      label = paste("details of nest", i)
    )
    expect_equal(
      chronology(x, nparam = syn$params, test = TRUE),
      stages[[i]]$test,
      label = paste("test output of nest", i)
    )
  }
})

test_that("estimated stages are consecutive days, in order", {
  for (i in names(syn$nests)[c(TRUE, FALSE, FALSE)]) {
    ans <- chronology(syn$nests[[i]], nparam = syn$params, details = TRUE)
    if (!inherits(ans, "Date")) {
      next # no estimate
    }
    expect_true(all(diff(as.numeric(ans)) == 1), label = i)
    stage <- match(names(ans), c("laying", "incubation", "young"))
    expect_false(anyNA(stage), label = i)
    expect_false(is.unsorted(stage), label = i)
  }
})
