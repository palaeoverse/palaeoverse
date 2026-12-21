# Assign observations to time bins

These functions assign observations to specified time bins based on
different approaches commonly applied in palaeobiology (see Details).

**\[deprecated\]** `bin_time()` is deprecated, use one of the other
`bin_time_*()` functions instead.

## Usage

``` r
bin_time(
  data,
  min_ma = "min_ma",
  max_ma = "max_ma",
  bins,
  method = "mid",
  reps = 100,
  fun = dunif,
  ...
)

bin_time_mid(data, min_ma = "min_ma", max_ma = "max_ma", bins)

bin_time_majority(data, min_ma = "min_ma", max_ma = "max_ma", bins)

bin_time_all(data, min_ma = "min_ma", max_ma = "max_ma", bins)

bin_time_random(data, min_ma = "min_ma", max_ma = "max_ma", bins, reps = 100)

bin_time_point(
  data,
  min_ma = "min_ma",
  max_ma = "max_ma",
  bins,
  reps = 100,
  fun = dunif,
  ...
)
```

## Arguments

- data:

  `data.frame`. A dataframe of the observations you wish to bin. This
  dataframe should contain at least two columns with `numeric` values:
  maximum age of observation and minimum age of observation (see
  `max_ma`, `min_ma`). If required, `numeric` ages can be generated from
  interval names via the
  [`look_up()`](https://palaeoverse.palaeoverse.org/dev/reference/look_up.md)
  function.

- min_ma:

  `character`. The name of the column you wish to be treated as the
  minimum age for `data` and `bins`, e.g. "min_ma" (default).

- max_ma:

  `character`. The name of the column you wish to be treated as the
  maximum age for `data` and `bins`, e.g. "max_ma" (default).

- bins:

  `data.frame`. A dataframe of the bins that you wish to allocate
  observations to such as that returned by
  [`time_bins()`](https://palaeoverse.palaeoverse.org/dev/reference/time_bins.md).
  This dataframe must contain at least the following named columns:
  "bin" and those specified to `max_ma` (default: "max_ma") and `min_ma`
  (default: "min_ma"). Columns `max_ma` and `min_ma` must be `numeric`
  values.

- method:

  `character`. The method desired for binning observations: "mid",
  "majority", "all", "random", or "point". This calls the corresponding
  `bin_time_*()` function.

- reps:

  `numeric`. A positive whole number specifying the number of
  replications for sampling. Defaults to 100.

- fun:

  `function`. A probability density function from the stats package such
  as [dunif](https://rdrr.io/r/stats/Uniform.html) or
  [dnorm](https://rdrr.io/r/stats/Normal.html).

- ...:

  Additional arguments passed to `fun`. These arguments may be required
  for function arguments without default values, or if you wish to
  overwrite the default argument value (see examples). `x` input values
  are generated internally based on the age range of the observation and
  should not be manually provided. Note that `x` input values range
  between 0 and 1, and function arguments should therefore be scaled to
  be within these bounds.

## Value

For `bin_time_mid()`, `bin_time_majority()` and `bin_time_all()`, a
`dataframe` of the original input `data` with the following appended
columns is returned: observation id (`id`), number of bins that the
observation age range covers (`n_bins`), bin assignment
(`bin_assignment`), and bin midpoint (`bin_midpoint`).

For `bin_time_majority()`, an additional column of the majority
percentage overlap (`overlap_percentage`) is also appended.

For `bin_time_random()` and `bin_time_point()`, a list of length `reps`
is returned with each element a copy of the `data` and appended columns
(random method: `bin_assignment` and `bin_midpoint`; point method:
`bin_assignment` and `point_estimates`).

## Details

Five approaches (methods) exist for assigning observations to time bins:

- Midpoint: `bin_time_mid()` is the simplest approach and uses the
  midpoint of the observation's age range to bin it.

- Majority: `bin_time_majority()` bins an observation into the bin which
  it most overlaps with. As part of this implementation, the majority
  percentage overlap of the observation is also calculated and returned
  as an additional column in `data`. If desired, these percentages can
  be used to further filter the dataset.

- All: `bin_time_all()` bins an observation into every bin its age range
  covers. For observations with age ranges of more than one bin, the
  observation is duplicated. Each observation is assigned an ID in the
  column `data$id` so that duplicates can be tracked. Additionally,
  `data$n_bins` records the number of bins each observation appears
  within.

- Random: `bin_time_random()` randomly samples X amount of bins (with
  replacement) from the bins that the observation's age range covers
  with equal probability regardless of bin length. Its `reps` argument
  determines the number of times the sample process is repeated. All
  replications are stored as individual elements within the returned
  list with an appended `bin_assignment` and `bin_midpoint` column to
  the original input `data`. If desired, users can easily bind this list
  using `do.call(rbind, x)`.

- Point: `bin_time_point()` randomly samples X (`reps`) amount of point
  age estimates from the age range of the observation. Sampling follows
  a user-input probability density function such as
  [dnorm](https://rdrr.io/r/stats/Normal.html) (see example 5). Users
  should also provide any additional arguments for the probability
  density function (see `...`). However, `x` (vector of quantiles)
  values should not be provided as these values are input from the age
  range of each observation. These values range between 0 and 1, and
  therefore function arguments should be scaled to be within these
  bounds. Its `reps` argument determines the number of times the sample
  process is repeated. All replications are stored as individual
  elements within the returned list with an appended `bin_assignment`
  and `point_estimates` column to the original input `data`. If desired,
  users can easily bind this list using `do.call(rbind, x)`.

## Developer(s)

Christopher D. Dean & Lewis A. Jones

## Reviewer(s)

William Gearty

## Examples

``` r
#Grab internal tetrapod data
data <- tetrapods[1:100, ]
bins <- time_bins()

#Assign via midpoint age of fossil occurrence data
ex1 <- bin_time_mid(data = data, bins = bins)

#Assign to all bins that age range covers
ex2 <- bin_time_all(data = data, bins = bins)

#Assign via majority overlap based on fossil occurrence age range
ex3 <- bin_time_majority(data = data, bins = bins)

#Assign randomly to overlapping bins based on fossil occurrence age range
ex4 <- bin_time_random(data = data, bins = bins, reps = 5)

#Assign point estimates following a normal distribution
ex5 <- bin_time_point(data = data, bins = bins, reps = 5, fun = dnorm,
                      mean = 0.5, sd = 0.25)
```
