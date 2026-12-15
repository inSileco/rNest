# Results recorded with the sp implementation (rNest 1.0.0), before the move
# to sf, with the ecodistricts layer built by the app.
ref_layer <- readRDS(test_path("fixtures", "layer_regions_sp.rds"))
eco <- rNest::ecodistrictscsv |>
  build_ecodistricts()

run_layer <- function(layer, ...) {
  tryCatch(
    active.nest(nw, nparam = np, progress = FALSE, layer = layer, ...),
    error = function(e) {
      structure(conditionMessage(e), class = "golden_error")
    }
  )
}

test_that("build_ecodistricts() builds one valid feature per ecodistrict", {
  expect_s3_class(eco, "sf")
  expect_equal(nrow(eco), 1239)
  expect_equal(sf::st_crs(eco), sf::st_crs(4269))
  expect_true(all(sf::st_is_valid(eco)))
})

test_that("active.nest() assigns the regions of a layer as with sp", {
  cases <- list(
    first_col = run_layer(eco),
    eco = run_layer(eco, id = "ecodistrict"),
    multi = run_layer(eco, id = c("provincesEN", "breeding_zone")),
    bz = run_layer(eco, id = "breeding_zone")
  )
  cases$region <- run_layer(
    eco,
    id = "breeding_zone",
    region = unique(cases$bz$region)[1]
  )
  cases$region_none <- run_layer(eco, id = "breeding_zone", region = "zzz")
  for (n in names(ref_layer)) {
    expect_equal(cases[[n]], ref_layer[[n]], label = n)
  }
})

test_that("a layer can be given as a shapefile path", {
  skip_on_cran()
  d <- tempfile()
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  f <- file.path(d, "eco.shp")
  suppressWarnings(sf::st_write(eco, f, quiet = TRUE))
  expect_equal(
    run_layer(sub("\\.shp$", "", f))$region,
    run_layer(eco)$region
  )
})

test_that("a layer can be given as an sp object", {
  skip_if_not_installed("sp")
  expect_equal(
    run_layer(sf::as_Spatial(eco), id = "breeding_zone"),
    run_layer(eco, id = "breeding_zone")
  )
})

# a single square around all nests, or far from them
square <- function(x, y, ...) {
  m <- cbind(x[c(1, 2, 2, 1)], y[c(1, 1, 2, 2)])
  sf::st_sf(..., geometry = rNest:::poly_from_xy(m, crs = 4269))
}
everywhere <- square(c(-150, -40), c(30, 80), name = "all")

# draws on a null pdf device: no window, no file
null_device <- function(...) grDevices::pdf(NULL)
close_devices <- function(n) {
  while (length(grDevices::dev.list()) > n) {
    grDevices::dev.off()
  }
}

test_that("active.nest() fails without nests to assign to a region", {
  expect_error(
    active.nest(nw, region = "a", nparam = np, progress = FALSE),
    "No layer or interactive choice"
  )
  away <- square(c(0, 1), c(0, 1), name = "away")
  expect_equal(
    unclass(run_layer(away)),
    "No nests found in the layer or first/id attribute with NA labels."
  )
  no_coord <- nw
  no_coord$lat <- NA
  expect_error(
    active.nest(no_coord, layer = everywhere, nparam = np, progress = FALSE),
    "No data"
  )
})

test_that("active.nest() warns about regions without a name", {
  unnamed <- everywhere
  unnamed$name <- NA_character_
  for (args in list(list(), list(id = "name"))) {
    expect_warning(
      expect_error(
        do.call(
          active.nest,
          c(list(nw, layer = unnamed, nparam = np, progress = FALSE), args)
        ),
        "No nests found in the layer"
      ),
      "Do not use NA as labels"
    )
  }
})

test_that("active.nest() can show the nests on the layer", {
  n <- length(grDevices::dev.list())
  null_device()
  on.exit(close_devices(n))
  expect_equal(
    run_layer(everywhere, locations = TRUE),
    run_layer(everywhere)
  )
})

test_that("active.nest() keeps the nests in the polygon that is drawn", {
  n <- length(grDevices::dev.list())
  on.exit(close_devices(n))
  xy <- unique(nw[!is.na(nw$lon), c("nest_id", "lon", "lat")])
  cut <- stats::median(xy$lon)
  west <- cbind(c(-150, cut, cut, -150), c(30, 30, 80, 80)) - 1e-6
  inside <- sort(xy$nest_id[xy$lon < cut - 1e-6])
  local_mocked_bindings(
    draw_poly = function() west,
    x11 = null_device,
    map = function(...) plot(c(-150, -40), c(30, 80), type = "n"),
    locator = function(...) list(x = c(-150, -40), y = c(30, 80))
  )
  # on a layer
  ans <- run_layer(everywhere, int.choice = TRUE, locations = TRUE)
  expect_equal(sort(ans$id), inside)
  expect_equal(unique(ans$region), "selected region")
  # on a map of the world
  null_device()
  ans <- active.nest(nw, int.choice = TRUE, nparam = np, progress = FALSE)
  expect_equal(sort(ans$id), inside)
})

test_that("active.nest() fails when no nest is in the polygon drawn", {
  n <- length(grDevices::dev.list())
  on.exit(close_devices(n))
  local_mocked_bindings(
    draw_poly = function() cbind(c(0, 1, 1), c(0, 0, 1)),
    x11 = null_device
  )
  expect_match(
    unclass(run_layer(everywhere, int.choice = TRUE)),
    "No nest found for the"
  )
})
