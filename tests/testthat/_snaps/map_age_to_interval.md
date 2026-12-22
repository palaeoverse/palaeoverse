# negative ages are forbidden

    Code
      map_age_to_interval(data.frame(max_ma = c(-1, 5), min_ma = c(-5, 1)),
      timescale = stages)
    Condition
      Error in `map_age_to_interval()`:
      ! Column "max_ma" in `data` must not contain negative values.

---

    Code
      map_age_to_interval(data.frame(a = c(NA, 5), b = c(-1, 1)), max_ma = "a",
      min_ma = "b", timescale = stages)
    Condition
      Error in `map_age_to_interval()`:
      ! Column "b" in `data` must not contain negative values.

---

    Code
      map_age_to_interval(data.frame(max_ma = 5, min_ma = 1), timescale = data.frame(
        interval_name = c("A", "B"), max_ma = c(0, 10), min_ma = c(-10, 0)))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "min_ma" in `scale` must not contain negative values.

# map_age_to_interval errors with unnamed args

    Code
      map_age_to_interval(data, stages)
    Condition
      Error in `map_age_to_interval()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      map_age_to_interval(data = data, stages)
    Condition
      Error in `map_age_to_interval()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      map_age_to_interval(data, stages, "foo")
    Condition
      Error in `map_age_to_interval()`:
      ! All arguments must be named (except for `data`).
      i Currently, there are 2 arguments that should be named.

# errors on wrong inputs

    Code
      map_age_to_interval(data)
    Condition
      Error in `map_age_to_interval()`:
      ! `timescale` must be of class <data.frame>, not absent.

---

    Code
      map_age_to_interval(1, timescale = time_bins(rank = "stage"))
    Condition
      Error in `map_age_to_interval()`:
      ! `data` must be of class <data.frame>, not the number 1.

---

    Code
      map_age_to_interval(data, max_ma = "foo", timescale = time_bins(rank = "stage"))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "foo" not found in `data`.

---

    Code
      map_age_to_interval(data.frame(max_ma = "a", min_ma = 1), timescale = time_bins(
        rank = "stage"))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "max_ma" in `data` must be of class <numeric>, not <character>.

---

    Code
      map_age_to_interval(data.frame(max_ma = 1, min_ma = "a"), timescale = time_bins(
        rank = "stage"))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "min_ma" in `data` must be of class <numeric>, not <character>.

---

    Code
      map_age_to_interval(data.frame(max_ma = 1, min_ma = 2), timescale = time_bins(
        rank = "stage"))
    Condition
      Error in `map_age_to_interval()`:
      ! Maximum age must be greater than or equal to minimum age.
      i Row(s) of `data` where "max_ma" is smaller than "min_ma": 1.

---

    Code
      map_age_to_interval(data, timescale = GTS2020)
    Condition
      Error in `map_age_to_interval()`:
      ! Intervals in `scale` must not overlap.
      i Overlapping intervals (first 3):
        * "Meghalayan" and "Upper/Late Holocene"
        * "Upper/Late Holocene" and "Holocene"
        * "Holocene" and "Quaternary"

---

    Code
      map_age_to_interval(data, timescale = data.frame(interval_name = "A", max_ma = NA_real_,
        min_ma = 0))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "max_ma" in `timescale` must not have missing values.

---

    Code
      map_age_to_interval(data, timescale = data.frame(interval_name = "A", max_ma = 100,
        min_ma = NA_real_))
    Condition
      Error in `map_age_to_interval()`:
      ! Column "min_ma" in `timescale` must not have missing values.

