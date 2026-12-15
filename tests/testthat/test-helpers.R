test_that("span() counts days, both ends included", {
  d <- as.Date(c("2000-05-01", "2000-05-10"))
  expect_equal(rNest:::span(d), 10)
  expect_equal(rNest:::span(d[1], as.Date("2000-05-03")), 3)
  expect_equal(rNest:::span(as.Date(character(0))), 0)
})

test_that("filldate() fills every day between the first and last date", {
  ans <- rNest:::filldate(c("2000-05-01", "2000-05-04"))
  expect_equal(ans, seq(as.Date("2000-05-01"), by = 1, length.out = 4))
})

test_that("hatching() detects an increase after a non-negative start", {
  expect_true(rNest:::hatching(c(0, 2, 1)))
  expect_false(rNest:::hatching(c(2, 1, 0)))
  expect_false(rNest:::hatching(c(-1, 2)))
})

test_that("sub_list() maps codes to their group name", {
  l <- list(nest = c("NN", "AN"), hatch = "HY")
  expect_equal(rNest:::sub_list(c("AN", "HY", "XX"), l), c("nest", "hatch", NA))
  expect_error(rNest:::sub_list("AN", list("AN")), "Not a named list")
  expect_error(
    rNest:::sub_list("AN", list(a = "AN", b = "AN")),
    "more than once"
  )
})


test_that("in_polygon() keeps the points inside a polygon, as splancs did", {
  square <- cbind(c(0, 1, 1, 0), c(0, 0, 1, 1))
  expect_equal(
    rNest:::in_polygon(c(0.5, 1.5, -0.1, 0.99), c(0.5, 0.5, 0.5, 0.01), square),
    c(TRUE, FALSE, FALSE, TRUE)
  )
  # closing the ring changes nothing
  expect_equal(
    rNest:::in_polygon(c(0.5, 1.5), c(0.5, 0.5), rbind(square, square[1, ])),
    c(TRUE, FALSE)
  )
  # concave (L-shaped)
  ell <- cbind(c(0, 2, 2, 1, 1, 0), c(0, 0, 1, 1, 2, 2))
  expect_equal(
    rNest:::in_polygon(c(0.5, 1.5, 1.5, 0.5), c(0.5, 0.5, 1.5, 1.5), ell),
    c(TRUE, TRUE, FALSE, TRUE)
  )
  # self-intersecting bow-tie: both lobes are inside
  bowtie <- cbind(c(0, 2, 2, 0), c(0, 2, 0, 2))
  expect_equal(
    rNest:::in_polygon(c(1.8, 0.2, 1, 1), c(1, 1, 0.2, 1.8), bowtie),
    c(TRUE, TRUE, FALSE, FALSE)
  )
  # pentagram: the centre is inside (nonzero winding, as splancs::inout())
  a <- pi / 2 + 4 * pi / 5 * 0:4
  star <- cbind(cos(a), sin(a))
  expect_true(rNest:::in_polygon(0, 0, star))
  # fewer than 3 vertices
  expect_equal(
    rNest:::in_polygon(c(0, 1), c(0, 1), square[1:2, ]),
    c(FALSE, FALSE)
  )
  expect_equal(rNest:::in_polygon(0, 0, matrix(numeric(0), ncol = 2)), FALSE)
})

test_that("dispatch() splits a longer period as rel.flex says", {
  # 30 days observed for 12 + 14 in theory: 4 days to share
  split30 <- function(rel.flex) {
    rNest:::dispatch(12, 14, incmin = 5, rearmin = 5, increar = 30, rel.flex)
  }
  expect_equal(split30(c(0, 0)), c(12, 18))
  expect_equal(split30(c(1, 0)), c(16, 14))
  expect_equal(split30(c(0.5, 0)), c(14, 16))
  expect_equal(split30(FALSE), c(14, 16)) # 30 * 12 / 26 = 13.8
  expect_equal(split30(NULL), c(14, 16))
})

test_that("dispatch() splits a shorter period as rel.flex says", {
  split22 <- function(rel.flex) {
    rNest:::dispatch(12, 14, incmin = 5, rearmin = 5, increar = 22, rel.flex)
  }
  expect_equal(split22(c(0, 0)), c(12, 10))
  expect_equal(split22(c(0, 1)), c(8, 14))
})

test_that("dispatch() keeps the observed periods", {
  # at least 15 days of incubation were observed, for 12 in theory
  expect_equal(
    rNest:::dispatch(12, 14, incmin = 15, rearmin = 5, increar = 30),
    c(15, 15)
  )
})

test_that("center() places the observations in the middle of the periods", {
  d <- as.Date("2000-06-01")
  inc <- stats::setNames(d + 0:3, rep("incubation", 4))
  rear <- stats::setNames(d + 10:13, rep("young", 4))
  # both periods fully observed
  expect_equal(rNest:::center(inc, rear, 4, 10), d, ignore_attr = TRUE)
  expect_equal(rNest:::center(inc, rear, 10, 4), d, ignore_attr = TRUE)
  # 6 days without observations in each period, that can't all be placed
  # between the two
  ans <- rNest:::center(inc, rear, 10, 10)
  expect_true(ans <= d && ans + 10 <= d + 10 && ans + 19 >= d + 13)
})

test_that("egg_stage_id() tells the laying from the incubation", {
  f <- rNest:::egg_stage_id
  expect_equal(f(c(4, 4), 4), c("incubation", "incubation"))
  expect_equal(f(c(1, 2), 4), c("laying", "laying"))
  # once incubating, a nest that loses eggs is still incubating
  expect_equal(f(c(1, 4, 3), 4), c("laying", "incubation", "incubation"))
})

test_that("unknown_nbeggs() tells if the number of eggs is unknown", {
  visits <- function(eggs, young, stage) {
    data.frame(eggs = eggs, young = young, stage_code = stage)
  }
  f <- rNest:::unknown_nbeggs
  expect_true(f(visits(-1, 0, "eggs"))$unknown)
  expect_true(f(visits(c(-1, 0), c(0, 3), c("eggs", "hatch")))$unknown)
  expect_false(f(visits(c(4, 0), c(0, -1), c("eggs", "hatch")))$unknown)
  # visits without a number of eggs are dropped when others have one
  ans <- f(visits(c(-1, 2, 4), c(0, 0, 0), "eggs"))
  expect_false(ans$unknown)
  expect_equal(ans$dat$eggs, c(2, 4))
})

test_that("breakshapepath() splits a path into folder and layer", {
  f <- rNest:::breakshapepath
  expect_equal(f("a/b/eco.shp"), c("a/b", "eco"))
  expect_equal(f("a/b/eco"), c("a/b", "eco"))
  expect_equal(f("eco.shp"), c(getwd(), "eco"))
})

test_that("as_layer() refuses what is not a layer", {
  expect_error(rNest:::as_layer(data.frame(x = 1)), "must be a path")
})
