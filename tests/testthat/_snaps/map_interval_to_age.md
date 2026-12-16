# intervals not in scale give NA and a warning

    Code
      out <- map_interval_to_age(data, scale = GTS2020)
    Condition
      Warning:
      2 intervals of `data` could not be found in `scale`: "foo" and "bar".

---

    Code
      out <- map_interval_to_age(data, scale = GTS2020)
    Condition
      Warning:
      4 intervals of `data` could not be found in `scale` (first 3): "a", "b", and "c".

# negative ages are forbidden in scale

    Code
      map_interval_to_age(data.frame(early_interval = "A", late_interval = "A"),
      scale = data.frame(interval_name = "A", max_ma = 0, min_ma = -10))
    Condition
      Error in `map_interval_to_age()`:
      ! Column "min_ma" in `scale` must not contain negative values.

# map_interval_to_age errors with unnamed args

    Code
      map_interval_to_age(data, GTS2020)
    Condition
      Error in `map_interval_to_age()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      map_interval_to_age(data = data, GTS2020)
    Condition
      Error in `map_interval_to_age()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      map_interval_to_age(data, GTS2020, "foo")
    Condition
      Error in `map_interval_to_age()`:
      ! All arguments must be named (except for `data`).
      i Currently, there are 2 arguments that should be named.

# errors on wrong inputs

    Code
      map_interval_to_age(data)
    Condition
      Error in `map_interval_to_age()`:
      ! `scale` must be of class <data.frame>, not absent.

---

    Code
      map_interval_to_age(1, scale = GTS2020)
    Condition
      Error in `map_interval_to_age()`:
      ! `data` must be of class <data.frame>, not the number 1.

---

    Code
      map_interval_to_age(data, early_interval = "foo", scale = GTS2020)
    Condition
      Error in `map_interval_to_age()`:
      ! Column "foo" not found in `data`.

---

    Code
      map_interval_to_age(data.frame(early_interval = 1, late_interval = "Danian"),
      scale = GTS2020)
    Condition
      Error in `map_interval_to_age()`:
      ! Column "early_interval" in `data` must be of class <character>, not <numeric>.

---

    Code
      map_interval_to_age(data, scale = data.frame(interval_name = "Danian"))
    Condition
      Error in `map_interval_to_age()`:
      ! Column "max_ma" not found in `scale`.

---

    Code
      map_interval_to_age(data, scale = data.frame(interval_name = NA, max_ma = 66,
        min_ma = 61.6))
    Condition
      Error in `map_interval_to_age()`:
      ! Column "interval_name" in `scale` must not have missing values.

---

    Code
      map_interval_to_age(data, scale = data.frame(interval_name = "Danian", max_ma = 1,
        min_ma = 2))
    Condition
      Error in `map_interval_to_age()`:
      ! Maximum age must be larger than or equal to minimum age.
      i Row(s) of `scale` where "max_ma" is smaller than "min_ma": 1.

---

    Code
      map_interval_to_age(data, scale = data.frame(interval_name = c("Danian",
        "Danian"), max_ma = c(66, 67), min_ma = c(61.6, 61.6)))
    Condition
      Error in `map_interval_to_age()`:
      ! Each interval name in `scale` must have a single set of boundaries.
      i Interval with several boundaries: "Danian".

---

    Code
      map_interval_to_age(data, scale = data.frame(interval_name = rep(c("a", "b",
        "c", "d"), each = 2), max_ma = rep(c(2, 3), 4), min_ma = 1))
    Condition
      Error in `map_interval_to_age()`:
      ! Each interval name in `scale` must have a single set of boundaries.
      i Intervals with several boundaries (first 3): "a", "b", and "c".

