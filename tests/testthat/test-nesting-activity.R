an <- active.nest(nw, nparam = np, progress = FALSE)

test_that("nesting.activity() gives the share of active nests per date", {
  ans <- nesting.activity(an)
  expect_equal(ans$date[1], "nb_nest")
  # one column per species with at least one dated nest
  expect_equal(
    sort(names(ans)[-1]),
    sort(unique(an$sp[!is.na(an$initiation)]))
  )
  expect_equal(sum(unlist(ans[1, -1])), sum(!is.na(an$initiation)))
  props <- as.matrix(ans[-1, -1])
  expect_true(all(props >= 0 & props <= 1))
})

test_that("nesting.activity() can pool by year", {
  ans <- nesting.activity(an, by = "year")
  expect_equal(
    sort(names(ans)[-1]),
    sort(unique(format(an$initiation[!is.na(an$initiation)], "%Y")))
  )
})

test_that("nesting.calendar() draws a calendar", {
  # draw on a null pdf device: no window, no file
  old <- options(device = function(...) grDevices::pdf(NULL, ...))
  on.exit(options(old))
  n <- length(grDevices::dev.list())
  expect_no_error(nesting.calendar(nesting.activity(an)))
  while (length(grDevices::dev.list()) > n) {
    grDevices::dev.off()
  }
})

test_that("nesting.activity() can pool species into groups", {
  ans <- nesting.activity(an, groups = list(g = c("AMRO", "MAWR")))
  ref <- nesting.activity(an)
  expect_true("g" %in% names(ans))
  expect_false(any(c("AMRO", "MAWR") %in% names(ans)))
  expect_equal(ans$g[1], sum(unlist(ref[1, c("AMRO", "MAWR")])))
  expect_warning(
    nesting.activity(an, groups = list(g = "AMRO", h = c("AMRO", "MAWR"))),
    "part of more than one group: AMRO"
  )
})

test_that("nesting.activity() can be limited to a range of dates", {
  ans <- nesting.activity(an, dates = c("06-01", "06-30"), n = FALSE)
  expect_equal(ans$date, sprintf("06-%02d", 1:30))
  ref <- nesting.activity(an)
  expect_equal(
    ans,
    ref[match(ans$date, ref$date), names(ans)],
    ignore_attr = "row.names"
  )
})

test_that("nesting.activity() can estimate the chronology first", {
  expect_equal(
    nesting.activity(nw, chronology = TRUE, nparam = np, progress = FALSE),
    nesting.activity(an)
  )
})

# Calls a function that draws on null pdf devices: no window, no file.
draw_null <- function(expr) {
  old <- options(device = function(...) grDevices::pdf(NULL, ...))
  n <- length(grDevices::dev.list())
  on.exit({
    options(old)
    while (length(grDevices::dev.list()) > n) {
      grDevices::dev.off()
    }
  })
  force(expr)
}
app_lang <- rNest:::i18n("tk.nesting.calendar", "fr")

test_that("nesting.calendar() draws a part of the calendar", {
  act <- nesting.activity(an)
  expect_no_error(draw_null(nesting.calendar(
    act,
    sp = c("AMRO", "MAWR"),
    dates = c("05-01", "08-31"),
    cons = 2,
    color.scale = FALSE,
    list_lang = app_lang
  )))
  expect_error(
    nesting.calendar(act, color = c("white", "red")),
    "Need 7 colors"
  )
})

test_that("nesting.calendar.pred() draws the calendar of predicted nests", {
  cal <- rNest:::nesting.pred(
    rNest::predictions,
    c(429, 431),
    list(a = c("COLO", "CAGO"), b = "YWAR")
  )
  draw <- function(...) {
    draw_null(rNest:::nesting.calendar.pred(cal, list_lang = app_lang, ...))
  }
  expect_no_error(draw(dates = c("04-01", "09-30")))
  expect_no_error(draw(sp = "429___a", color.scale = FALSE))
  expect_error(draw(color = "white"), "7")
})
