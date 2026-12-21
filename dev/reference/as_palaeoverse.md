# Create a `palaeoverse_data` object to store default argument values

This function allows you to define default argument values so that they
are automatically used in subsequent `palaeoverse` functions.

## Usage

``` r
as_palaeoverse(data, lat, lng)
```

## Arguments

- data:

  `data.frame`. The occurrence dataframe that will be passed as input to
  other `palaeoverse` functions.

- lat:

  `character`. The name of the column you wish to be treated as the
  input latitude (e.g. "lat" or "p_lat"). This column should contain
  numerical values.

- lng:

  `character`. The name of the column you wish to be treated as the
  input longitude (e.g. "lng" or "p_lng"). This column should contain
  numerical values.

## Details

`as_palaeoverse()` records column names to use in other `palaeoverse`
functions so that you don't need to pass these names every time. You can
find pre-filled templates for common data sources in the "Templates"
section below.

These column names are stored in the data attributes, available via
[`attributes()`](https://rdrr.io/r/base/attributes.html). Note that some
functions (e.g. [`merge()`](https://rdrr.io/r/base/merge.html) or
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html))
remove the attributes of their input, so it is best to process the data
before calling `as_palaeoverse()` and the other `palaeoverse` functions.

All `palaeoverse` functions use this preference order:

1.  if a value is explicitly passed in a call, e.g.
    `bin_lat(lat = "lat", ...)`, then it is used;

2.  if the value is not explicitly passed, e.g. `bin_lat(...)` without
    specifying `lat` then the function will first look for the
    corresponding attribute (in this case, `"lat"`) which would have
    been stored by `as_palaeoverse()`:

    a\. if this attribute is found, it is used;

    b\. otherwise, the default argument value is used.

## Templates

We provide pre-filled templates for common data providers. You can use
these templates in your code but you should ensure that they match your
data. Feel free to [open an
issue](https://github.com/palaeoverse/palaeoverse/issues) to suggest
additional templates, or if you think an existing one needs updating.

Note that these templates might change in the future as data providers
update them.

**Paleobiology Database (PBDB)**

    as_palaeoverse(data, lat = "lat", lng = "lng")

**Darwin Core (e.g. GBIF)**

    as_palaeoverse(data, lat = "decimalLatitude", lng = "decimalLongitude")

## Examples

``` r
# We have a dataframe where the latitude values are stored in "my_lat" column
dat <- data.frame(
  genus = c("Procolophon", "Araeoscelis", "Broiliellus"),
  latitude = c(-32.10, 33.61, 33.80),
  longitude = c(26.50, -98.93, -99.20)
)

# We can store this information as an attribute with as_palaeoverse()
dat <- as_palaeoverse(dat, lat = "latitude", lng = "longitude")

# Other palaeoverse functions that have a "lat" argument will now automatically use
# this information (unless another value is explicitly passed in the call)
bins <- lat_bins_degrees(size = 10)
bin_lat(data = dat, bins = bins)
#>         genus latitude longitude lat_bin lat_max lat_mid lat_min
#> 1 Procolophon   -32.10     26.50      13     -30     -35     -40
#> 2 Araeoscelis    33.61    -98.93       6      40      35      30
#> 3 Broiliellus    33.80    -99.20       6      40      35      30
#> 
#> A <data.frame> with 3 rows and 7 columns.
#> ℹ Attributes:
#>   • lat: "latitude"
#>   • lng: "longitude"
```
