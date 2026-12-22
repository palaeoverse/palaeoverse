# Changelog

## palaeoverse (development version)

This version contains many breaking changes. See the 2.0 migration guide
for guidance to update existing code.

### Breaking changes

- `palaeoverse` requires R \>= 4.1.0
  ([\#181](https://github.com/palaeoverse/palaeoverse/issues/181)).

- All functions now require arguments to be fully named, except for the
  first argument in some cases
  ([\#216](https://github.com/palaeoverse/palaeoverse/issues/216)).

- In
  [`lat_bins_area()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_area.md),
  the argument `n` is deprecated and replaced by `n_bins`
  ([\#349](https://github.com/palaeoverse/palaeoverse/issues/349)).

- In
  [`bin_space()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_space.md),
  the arguments `spacing`, `sub_grid`, and `return` are deprecated. and
  a new argument `bins` is added. The same functionality is made
  possible with the new
  [`space_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/space_bins.md)
  (see “New features”)
  ([\#344](https://github.com/palaeoverse/palaeoverse/issues/344)).

- In
  [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md),
  the argument `by` is deprecated and replaced by `sort`
  ([\#383](https://github.com/palaeoverse/palaeoverse/issues/383)).

- [`bin_time()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  is deprecated, use
  [`bin_time_mid()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md),
  [`bin_time_majority()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md),
  [`bin_time_all()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md),
  [`bin_time_random()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md),
  or
  [`bin_time_point()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  instead.
  [`bin_time_random()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  and
  [`bin_time_point()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  now return a `data.frame` instead of a list of `data.frame`s
  ([\#400](https://github.com/palaeoverse/palaeoverse/issues/400)).

### New features

- New
  [`space_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/space_bins.md)
  to generate spatial bins. The output of this function can be passed to
  the `bins` argument of
  [`bin_space()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_space.md)
  ([\#344](https://github.com/palaeoverse/palaeoverse/issues/344)).

- New
  [`as_palaeoverse()`](https://palaeoverse.palaeoverse.org/dev/reference/as_palaeoverse.md)
  to define default values for arguments used in several `palaeoverse`
  functions, so that it is no longer necessary to explicitly pass them.
  For example, after `as_palaeoverse(my_data, lat = "latitude")`, it is
  no longer necessary to specify `lat` in `bin_lat(my_data)`
  ([\#295](https://github.com/palaeoverse/palaeoverse/issues/295)).

### Bug fixes

- [`lat_bins_area()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_area.md)
  now errors if `r` is negative or if `min == max`
  ([\#321](https://github.com/palaeoverse/palaeoverse/issues/321)).

- [`tax_range_space()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_space.md)
  now errors if `spacing` is a numeric vector
  ([\#325](https://github.com/palaeoverse/palaeoverse/issues/325)).

- [`tax_check()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_check.md)
  now errors if `start = NULL`
  ([\#336](https://github.com/palaeoverse/palaeoverse/issues/336)).

- [`tax_certainty()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_certainty.md)
  now handles data frames with zero or one row correctly
  ([@chenyangsu](https://github.com/chenyangsu),
  [\#396](https://github.com/palaeoverse/palaeoverse/issues/396)).

## palaeoverse 1.5.0

CRAN release: 2026-06-11

### New features

- Added
  [`tax_certainty()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_certainty.md)
  ([\#109](https://github.com/palaeoverse/palaeoverse/issues/109))
- Added `group` argument to
  [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  and
  [`tax_range_strat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)
  and improved plotting
  ([\#120](https://github.com/palaeoverse/palaeoverse/issues/120))
- Made bin durations more even and added `n_bins` option in
  [`time_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md)
  ([\#131](https://github.com/palaeoverse/palaeoverse/issues/131))
- Added `autofit` argument to
  [`axis_geo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)
  which, when enabled, automatically adjusts the sizes of individual
  interval labels to fit within the interval boxes
  ([\#21](https://github.com/palaeoverse/palaeoverse/issues/21))
- Added `title` argument to
  [`axis_geo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)
  which can be used to add a title to the axis with the timescale
  ([\#133](https://github.com/palaeoverse/palaeoverse/issues/133))
- Increased efficiency and reduced hackiness of
  [`group_apply()`](https://palaeoverse.palaeoverse.org/dev/reference/group_apply.md)
  ([\#135](https://github.com/palaeoverse/palaeoverse/issues/135))
- Downloads related to the
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  function are now retried if they fail
  ([\#137](https://github.com/palaeoverse/palaeoverse/issues/137))

### Other changes

- [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  and
  [`tax_range_strat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)
  now reset row names of the output
  ([\#120](https://github.com/palaeoverse/palaeoverse/issues/120)).

## palaeoverse 1.4.0

CRAN release: 2024-10-14

### New features

- Several updates to
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  - Mantle reference frame models removed
  - TorsvikCocks2017 model added
  - Added updated reconstruction files (1 myr resolution)
- Added
  [`lat_bins_area()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_area.md)
  ([\#114](https://github.com/palaeoverse/palaeoverse/issues/114))
- Replaced
  [`lat_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins.md)
  with
  [`lat_bins_degrees()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_degrees.md)
- Made all functions tibble-friendly
  ([\#118](https://github.com/palaeoverse/palaeoverse/issues/118))

### Bug fixes

- Fixed point plotting bug in
  [`tax_range_strat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)

## palaeoverse 1.3.0

CRAN release: 2024-04-16

### New features

- Added plot customisability to
  [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  ([\#99](https://github.com/palaeoverse/palaeoverse/issues/99))
- Update
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  to handle updates with GPlates API
  ([\#112](https://github.com/palaeoverse/palaeoverse/issues/112))
- New function to create stratigraphic range plots,
  [`tax_range_strat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)
  ([\#97](https://github.com/palaeoverse/palaeoverse/issues/97))
- Added age arguments (`max_ma`/`min_ma`) to
  [`bin_time()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  ([\#106](https://github.com/palaeoverse/palaeoverse/issues/106))
- Added warning to
  [`bin_time()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  ([\#104](https://github.com/palaeoverse/palaeoverse/issues/104))
- Improved link accessibility
  ([\#88](https://github.com/palaeoverse/palaeoverse/issues/88))

### Bug fixes

- Fix superfluous columns in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  ([\#110](https://github.com/palaeoverse/palaeoverse/issues/110))

## palaeoverse 1.2.1

CRAN release: 2023-08-17

### New features

- Added ability to use custom bins for
  [`tax_expand_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_expand_time.md)
  ([\#94](https://github.com/palaeoverse/palaeoverse/issues/94))

### Bug fixes

- Fixed handling of multiple models in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  ([\#92](https://github.com/palaeoverse/palaeoverse/issues/92))
- Fixed custom ticks behavior for
  [`axis_geo_phylo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)

## palaeoverse 1.2.0

CRAN release: 2023-04-18

### New features

- [`time_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md)
  updated to enable users to call geological time scales from Macrostrat
- Removed `deeptime` dependency
- Updated font colors in GTS2012 and GTS2020 based on background
  luminance
- Added two tutorial vignettes
  ([\#31](https://github.com/palaeoverse/palaeoverse/issues/31))

### Bug fixes

- Fixed minor documentation error in
  [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
- Fixed unnecessary column output in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  ([\#78](https://github.com/palaeoverse/palaeoverse/issues/78))
- Fixed binding issues with the “point” method in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  for some specific datasets
  ([\#78](https://github.com/palaeoverse/palaeoverse/issues/78))
- Fixed multi-model call in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  for the “point” method which did not return all requested model
  coordinates
  ([\#82](https://github.com/palaeoverse/palaeoverse/issues/82))
- Fixed an erroneous entry in
  [`interval_key()`](https://palaeoverse.palaeoverse.org/dev/reference/interval_key.md)
  ([\#84](https://github.com/palaeoverse/palaeoverse/issues/84))
- Fixed a
  [`tax_range_space()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_space.md)
  bug for custom column names

## palaeoverse 1.1.1

CRAN release: 2023-02-16

### New features

- palaeoverse now requires `deeptime` (\>= 1.0.0)
- Added additional test to catch when Zenodo is offline
  ([`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md))
- Added a `coords` argument to the
  [`tax_range_space()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_space.md)
  function to control whether coordinates are returned
- [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  documentation updated to reflect updates to GPlates Web Service
  ([\#74](https://github.com/palaeoverse/palaeoverse/issues/74))
- MULLER2022 plate rotation model made available in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  ([\#74](https://github.com/palaeoverse/palaeoverse/issues/74))
- model argument in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  now allows multiple models to be called - palaeogeographic uncertainty
  is now calculated on the requested models
- max distance calculations in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)’s
  uncertainty functionality updated to use
  [`geosphere::distGeo()`](https://rdrr.io/pkg/geosphere/man/distGeo.html)

## palaeoverse 1.1.0

CRAN release: 2023-01-12

### New features

- Added package-level documentation function
- [`bin_time()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  now accepts user-defined probability function
  ([\#20](https://github.com/palaeoverse/palaeoverse/issues/20))
- [`lat_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins.md)
  now accepts user-defined latitudinal range
  ([\#23](https://github.com/palaeoverse/palaeoverse/issues/23))
- [`bin_lat()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_lat.md)
  now has functionality for handling boundary occurrences
  ([\#23](https://github.com/palaeoverse/palaeoverse/issues/23))
- [`tax_unique()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_unique.md)
  now supports arbitrary higher taxonomic levels
  ([\#52](https://github.com/palaeoverse/palaeoverse/issues/52))
- [`time_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md)
  now supports user input dataframes
  ([\#19](https://github.com/palaeoverse/palaeoverse/issues/19))
- [`tax_unique()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_unique.md)
  now supports returning the unique names appended to the input
  dataframe
  ([\#51](https://github.com/palaeoverse/palaeoverse/issues/51))

### Bug fixes

- Updated
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  reconstruction files to use an hexagonal equal-area grid
  ([\#59](https://github.com/palaeoverse/palaeoverse/issues/59))
- Added error handling for when GPlates and Zenodo is offline
- Added default value for the round argument in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
- Resolved issue with chunk processing in
  [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
- Fixed the behavior of `time_bins(scale = "GTS2012")`
  ([\#62](https://github.com/palaeoverse/palaeoverse/issues/62))
- Fixed tests when suggested packages were not installed
  ([\#64](https://github.com/palaeoverse/palaeoverse/issues/64))
- Removed dependence of tests on divDyn and deeptime
  ([\#64](https://github.com/palaeoverse/palaeoverse/issues/64))
- Fixed
  [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  example ([\#60](https://github.com/palaeoverse/palaeoverse/issues/60))
- Fixed
  [`look_up()`](https://palaeoverse.palaeoverse.org/dev/reference/look_up.md)
  issue when handling pre-Cambrian occurrences
  ([\#63](https://github.com/palaeoverse/palaeoverse/issues/63))
- [`tax_unique()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_unique.md)
  now retains homonyms from different higher taxonomic groups
  ([\#50](https://github.com/palaeoverse/palaeoverse/issues/50))
- Fixed
  [`axis_geo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)
  for phylogenies
  ([\#68](https://github.com/palaeoverse/palaeoverse/issues/68))

## palaeoverse 1.0.0

CRAN release: 2022-10-31

First full release of the palaeoverse R package. The package provides
functions to help streamline analyses and improve code readability and
reproducibility.
