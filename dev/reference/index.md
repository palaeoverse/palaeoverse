# Package index

## Data cleaning and preparing

Functions for cleaning and preparing occurrence or taxonomic data for
downstream analyses.

- [`as_palaeoverse()`](https://palaeoverse.palaeoverse.org/dev/reference/as_palaeoverse.md)
  :

  Create a `palaeoverse_data` object to store default argument values

- [`tax_check()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_check.md)
  : Taxonomic spell check

- [`phylo_check()`](https://palaeoverse.palaeoverse.org/dev/reference/phylo_check.md)
  : Check phylogeny tip names

- [`tax_unique()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_unique.md)
  : Filter occurrences to unique taxa

- [`palaeorotate()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  [`palaeorotate_grid()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  [`palaeorotate_point()`](https://palaeoverse.palaeoverse.org/dev/reference/palaeorotate.md)
  **\[deprecated\]** : Palaeorotate fossil occurrences

- [`look_up()`](https://palaeoverse.palaeoverse.org/dev/reference/look_up.md)
  : Look up geological intervals and assign geological stages

- [`tax_expand_lat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_expand_lat.md)
  : Generate pseudo-occurrences from latitudinal range data

- [`tax_expand_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_expand_time.md)
  : Generate pseudo-occurrences from temporal range data

- [`tax_certainty()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_certainty.md)
  : Classify the certainty of taxonomic identifications

## Data binning

Functions for binning occurrence data.

- [`bin_lat()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_lat.md)
  : Assign fossil occurrences to latitudinal bins
- [`bin_space()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_space.md)
  [`plot(`*`<palaeoverse_bin_space>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/bin_space.md)
  : Assign fossil occurrences to spatial bins
- [`bin_time()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  [`bin_time_mid()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  [`bin_time_majority()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  [`bin_time_all()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  [`bin_time_random()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  [`bin_time_point()`](https://palaeoverse.palaeoverse.org/dev/reference/bin_time.md)
  **\[deprecated\]** : Assign observations to time bins

## Data summarisation

Functions to summarise occurrence-level data.

- [`tax_range_space()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_space.md)
  : Calculate the geographic range of fossil taxa
- [`tax_range_time()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  [`plot(`*`<palaeoverse_tax_range_time>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_time.md)
  : Calculate the temporal range of fossil taxa

## Data visualization

Functions to aid in the visualisation of data and analysis results.

- [`axis_geo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)
  [`axis_geo_phylo()`](https://palaeoverse.palaeoverse.org/dev/reference/axis_geo.md)
  : Add an axis with a geological timescale
- [`tax_range_strat()`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)
  [`plot(`*`<palaeoverse_tax_range_strat>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/tax_range_strat.md)
  : Calculate the stratigraphic ranges of fossil taxa

## Auxiliary functions

Functions to support further functionality.

- [`lat_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins.md)
  **\[deprecated\]** : Generate equal-width latitudinal bins
- [`lat_bins_area()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_area.md)
  [`plot(`*`<palaeoverse_lat_bins_area>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_area.md)
  : Generate equal-area latitudinal bins
- [`lat_bins_degrees()`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_degrees.md)
  [`plot(`*`<palaeoverse_lat_bins_degrees>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/lat_bins_degrees.md)
  : Generate equal-width latitudinal bins
- [`space_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/space_bins.md)
  [`plot(`*`<palaeoverse_space_bins>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/space_bins.md)
  : Generate H3 spatial bins
- [`time_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md)
  [`plot(`*`<palaeoverse_time_bins>`*`)`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md)
  : Generate time bins
- [`group_apply()`](https://palaeoverse.palaeoverse.org/dev/reference/group_apply.md)
  : Apply a function over grouping(s) of data

## Built-in data

palaeoverse comes with a selection of built-in datasets that are used in
examples to illustrate various use cases.

- [`GTS2012`](https://palaeoverse.palaeoverse.org/dev/reference/GTS2012.md)
  : Geological Timescale 2012
- [`GTS2020`](https://palaeoverse.palaeoverse.org/dev/reference/GTS2020.md)
  : Geological Timescale 2020
- [`interval_key`](https://palaeoverse.palaeoverse.org/dev/reference/interval_key.md)
  : Example dataset: Interval key for the look_up function
- [`reefs`](https://palaeoverse.palaeoverse.org/dev/reference/reefs.md)
  : Example dataset: Phanerozoic reefs from the PaleoReefs Database
- [`tetrapods`](https://palaeoverse.palaeoverse.org/dev/reference/tetrapods.md)
  : Example dataset: Early tetrapod data from the Paleobiology Database
