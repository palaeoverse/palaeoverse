# palaeoverse (development version)

This version contains many breaking changes. See the 2.0 migration guide for
guidance to update existing code.

## Breaking changes

* `palaeoverse` requires R >= 4.1.0 (#181).

* All functions now require arguments to be fully named, except for the first
  argument in some cases (#216).

* In `lat_bins_area()`, the argument `n` is deprecated and replaced by `n_bins` (#349).

* In `bin_space()`, the arguments `spacing`, `sub_grid`, and `return` are deprecated.
  and a new argument `bins` is added. The same functionality is made possible with
  the new `space_bins()` (see "New features") (#344).

* In `tax_range_time()`, the argument `by` is deprecated and replaced by `sort` (#383).

* `bin_time()` is deprecated, use `bin_time_mid()`, `bin_time_majority()`,
  `bin_time_all()`, `bin_time_random()`, or `bin_time_point()` instead.
  `bin_time_random()` and `bin_time_point()` now return a `data.frame` instead
  of a list of `data.frame`s (#400).

## New features

* New `space_bins()` to generate spatial bins. The output of this function can be passed
 to the `bins` argument of `bin_space()` (#344).

* New `as_palaeoverse()` to define default values for arguments used in several `palaeoverse`
  functions, so that it is no longer necessary to explicitly pass them. For example, 
  after `as_palaeoverse(my_data, lat = "latitude")`, it is no longer necessary to specify
  `lat` in `bin_lat(my_data)` (#295).

* Functions that add columns to the input data now print a message listing the
  existing columns that they overwrite. This applies to `bin_lat()`, `bin_time_*()`,
  `look_up()`, `palaeorotate()`, `tax_certainty()`, `tax_expand_time()`, and
  `tax_unique()`.
  
## Bug fixes

* `lat_bins_area()` now errors if `r` is negative or if `min == max` (#321).

* `tax_range_space()` now errors if `spacing` is a numeric vector (#325).

* `tax_check()` now errors if `start = NULL` (#336).

* `tax_certainty()` now handles data frames with zero or one row correctly
  (@chenyangsu, #396).

# palaeoverse 1.5.0

## New features

* Added `tax_certainty()` (#109)
* Added `group` argument to `tax_range_time()` and `tax_range_strat()` and improved plotting (#120)
* Made bin durations more even and added `n_bins` option in `time_bins()` (#131)
* Added `autofit` argument to `axis_geo()` which, when enabled, automatically adjusts the sizes of individual interval labels to fit within the interval boxes (#21)
* Added `title` argument to `axis_geo()` which can be used to add a title to the axis with the timescale (#133)
* Increased efficiency and reduced hackiness of `group_apply()` (#135)
* Downloads related to the `palaeorotate()` function are now retried if they fail (#137)

## Other changes

* `tax_range_time()` and `tax_range_strat()` now reset row names of the output (#120).

# palaeoverse 1.4.0

## New features

* Several updates to `palaeorotate()`
  * Mantle reference frame models removed
  * TorsvikCocks2017 model added
  * Added updated reconstruction files (1 myr resolution)
* Added `lat_bins_area()` (#114)
* Replaced `lat_bins()` with `lat_bins_degrees()`
* Made all functions tibble-friendly (#118)

## Bug fixes

* Fixed point plotting bug in `tax_range_strat()`

# palaeoverse 1.3.0

## New features

* Added plot customisability to `tax_range_time()` (#99)
* Update `palaeorotate()` to handle updates with GPlates API (#112)
* New function to create stratigraphic range plots, `tax_range_strat()` (#97)
* Added age arguments (`max_ma`/`min_ma`) to `bin_time()` (#106)
* Added warning to `bin_time()` (#104)
* Improved link accessibility (#88)

## Bug fixes

* Fix superfluous columns in `palaeorotate()` (#110)

# palaeoverse 1.2.1

## New features

* Added ability to use custom bins for `tax_expand_time()` (#94)

## Bug fixes

* Fixed handling of multiple models in `palaeorotate()` (#92)
* Fixed custom ticks behavior for `axis_geo_phylo()`

# palaeoverse 1.2.0

## New features

* `time_bins()` updated to enable users to call geological time scales from Macrostrat
* Removed `deeptime` dependency
* Updated font colors in GTS2012 and GTS2020 based on background luminance
* Added two tutorial vignettes (#31)

## Bug fixes

* Fixed minor documentation error in `tax_range_time()`
* Fixed unnecessary column output in `palaeorotate()` (#78)
* Fixed binding issues with the "point" method in `palaeorotate()` for some specific datasets (#78)
* Fixed multi-model call in `palaeorotate()` for the "point" method which did not return all requested model coordinates (#82)
* Fixed an erroneous entry in `interval_key()` (#84)
* Fixed a `tax_range_space()` bug for custom column names

# palaeoverse 1.1.1

## New features

* palaeoverse now requires `deeptime` (>= 1.0.0)
* Added additional test to catch when Zenodo is offline (`palaeorotate()`)
* Added a `coords` argument to the `tax_range_space()` function to control whether coordinates are returned
* `palaeorotate()` documentation updated to reflect updates to GPlates Web Service (#74)
* MULLER2022 plate rotation model made available in `palaeorotate()` (#74)
* model argument in `palaeorotate()` now allows multiple models to be called - palaeogeographic uncertainty is now calculated on the requested models
* max distance calculations in `palaeorotate()`'s uncertainty functionality updated to use `geosphere::distGeo()`

# palaeoverse 1.1.0

## New features

* Added package-level documentation function
* `bin_time()` now accepts user-defined probability function (#20)
* `lat_bins()` now accepts user-defined latitudinal range (#23)
* `bin_lat()` now has functionality for handling boundary occurrences (#23)
* `tax_unique()` now supports arbitrary higher taxonomic levels (#52)
* `time_bins()` now supports user input dataframes (#19)
* `tax_unique()` now supports returning the unique names appended to the input dataframe (#51)

## Bug fixes

* Updated `palaeorotate()` reconstruction files to use an hexagonal equal-area grid (#59)
* Added error handling for when GPlates and Zenodo is offline
* Added default value for the round argument in `palaeorotate()`
* Resolved issue with chunk processing in `palaeorotate()`
* Fixed the behavior of `time_bins(scale = "GTS2012")` (#62)
* Fixed tests when suggested packages were not installed (#64)
* Removed dependence of tests on divDyn and deeptime (#64)
* Fixed `tax_range_time()` example (#60)
* Fixed `look_up()` issue when handling pre-Cambrian occurrences (#63)
* `tax_unique()` now retains homonyms from different higher taxonomic groups (#50)
* Fixed `axis_geo()` for phylogenies (#68)

# palaeoverse 1.0.0
First full release of the palaeoverse R package.
The package provides functions to help streamline analyses and improve code readability and reproducibility.
