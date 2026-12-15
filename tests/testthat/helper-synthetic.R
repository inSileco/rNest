# Synthetic nests, see fixtures/make-synthetic-nests.R. This file is also used
# by fixtures/record-synthetic-results.R.

# Arguments of chronology() under which the synthetic nests are tested.
syn_args <- list(
  default = list(),
  nact_false = list(nact = FALSE),
  minclutch_false = list(minclutch = FALSE),
  flex_proportional = list(rel.flex = FALSE),
  flex_all_incub = list(rel.flex = c(1, 1)),
  flex_mixed = list(rel.flex = c(0.5, 0.2)),
  lsc_custom = list(
    lsc = list(nest = "AB", laying = "HA", hatch = "FR", fledge = "RF")
  )
)

# The parameters, and the visits as a list with one data.frame per nest.
read_synthetic <- function(dir) {
  read <- function(f) {
    read.csv(file.path(dir, f), na.strings = "", stringsAsFactors = FALSE)
  }
  nests <- read("synthetic_nests.csv")
  list(
    params = read("synthetic_params.csv"),
    nests = split(nests, nests$nest_id)
  )
}

# The result of chronology() for one nest, as a one-row data.frame. The start
# of the incubation and the hatching are read from the day-by-day stages: some
# arguments only move these. A nest that makes chronology() fail gets the
# warning "error", so that the known failures are recorded too; the warning
# about laying codes without eggs is recorded as well.
syn_dates <- function(x, params, scenario = "default") {
  args <- c(list(x, nparam = params), syn_args[[scenario]])
  note <- NA_character_
  run <- function(args) {
    tryCatch(
      suppressWarnings(withCallingHandlers(
        do.call(chronology, args),
        rNest_laying_code = function(w) note <<- conditionMessage(w)
      )),
      error = function(e) c(NA, NA, "error", NA, NA)
    )
  }
  ans <- run(args)
  stages <- run(c(args, details = TRUE))
  first <- function(stage) as.character(stages[match(stage, names(stages))])
  data.frame(
    scenario = scenario,
    nest_id = x$nest_id[1],
    initiation = as.character(ans[1]),
    incubation = first("incubation"),
    hatching = first("young"),
    fledging = as.character(ans[2]),
    warning = if (is.na(ans[3])) note else as.character(ans[3]),
    len_active = as.numeric(ans[4]),
    span_error = as.numeric(ans[5])
  )
}
