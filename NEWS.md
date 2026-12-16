# rNest (development version)

* sp is no longer a dependency: spatial layers are handled with sf from end to
  end. `active.nest(layer = )` takes an `sf` object or a path to a shapefile;
  an sp `SpatialPolygonsDataFrame` is still accepted and converted with
  `sf::st_as_sf()`. Nests are assigned to the same regions as before (planar
  point-in-polygon, first matching polygon).
* splancs is no longer a dependency either (it depends on sp): polygons drawn
  with `int.choice = TRUE` are read with `locator()`, and the nests inside them
  are found with the same nonzero winding rule as `splancs::inout()`. rNest no
  longer installs sp.
* data.table and plyr are replaced by dplyr and tibble (with the native
  pipe and the `.data` pronoun). Results are unchanged and are still returned
  as data frames.
* Datasets are lazy-loaded (`LazyData: true`) and the package reads them as
  `rNest::nestwatch`, `rNest::nesting_parameters_subset`, etc. `chronology()` and
  `active.nest()` with `nparam = NULL` now use the package's
  `nesting_parameters_subset` instead of a copy in the global environment, and
  `rNest()`/`rNid()` no longer load the datasets into the global environment.
* `chronology(rel.flex = NULL)` now adjusts the incubation and the rearing in
  proportion to their lengths, as documented, instead of failing.
* A nest that could not be estimated because of a laying code (`FR`) on a visit
  without eggs is now estimated without this code. `chronology()` gives a
  warning, and `active.nest()` reports it in the column `warning`. Estimates of
  other nests are unchanged.
* The dataset `nestingparameters` is renamed `nesting_parameters_subset`. Its
  content is unchanged.
* New dataset `rnest_results`: the nesting dates published by Birds Canada on
  NatureCounts for 311 species, by ecodistrict.
* New dataset `nesting_parameters`: the nesting parameters of the 379 species
  of Rousseu and Drolet (2017), read from the report, with the maximum clutch
  size of BIRDBASE. It can be given to `chronology()` and `active.nest()` as
  `nparam`.
* New function `read_nwt_nut_data()` reads the spreadsheet of breeding dates
  of birds in the Northwest Territories and Nunavut compiled by Coulton and
  Robertson (2009), used by Rousseu and Drolet (2017).
* The help pages of the datasets now describe every column, the sources and the
  known limits of the data.



# rNest 1.0.0

rNest is now maintained by inSileco. The original package by Francois Rousseu
and Bruno Drolet is still available, unchanged, at
[frousseu/rNest](https://github.com/frousseu/rNest).

## Breaking changes

* rNest now requires R >= 4.2.0 and installs on current versions of R.
* Dependencies removed from CRAN (rgdal, rgeos, maptools) are dropped: spatial
  layers are read with sf. Packages previously listed in `Depends` are now in
  `Imports`, so they are no longer attached with rNest.
* The license changed from GPL 2.0 to MIT, with the agreement of the original
  authors.

## Other changes

* Documentation and `NAMESPACE` are generated with roxygen2.
* New "Get started" vignette (`vignette("rNest")`) and a pkgdown site.
* `windows()` calls are replaced by a cross-platform plot device whose size is
  capped to fit the screen; the windows of the Tcl/Tk interface were resized.
* `data()` calls name the package they load from (fixes the mapdata call).
* Data sets were resaved, with smaller files.
* New tests compare results with reference outputs produced by v0.2.2 on
  R 3.2.0 (`inst/old_results/`).
* Continuous integration with GitHub Actions (R CMD check on Linux and Windows).



# rNest 0.2.2

Last release of the original code base, which depends on rgdal, rgeos and
maptools and only runs on old versions of R (R 3.2.0, see the Dockerfile in
that tag).

* Core functions: `active.nest()` and `chronology()` estimate the chronology of
  each nest (first egg and fledging dates) from nest visits and species nesting
  parameters; `nesting.activity()` and `nesting.calendar()` compute and draw
  nesting calendars.
* `rNest()` (English) and `rNid()` (French) open a Tcl/Tk interface, which also
  offers nesting calendars predicted by ecodistrict across Canada.
* 0.2.1–0.2.2: code reformatted, dead code removed, interface text moved to
  YAML files, the Tcl/Tk app gathered in a single file, and a minimal test
  suite added.
