# tax_range_space_lat() works

    Code
      tax_range_space_lat(data = data.frame())
    Condition
      Error in `tax_range_space_lat()`:
      ! `data` must have at least one row.

---

    Code
      tax_range_space_lat(data = data.frame(x = 1))
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "genus" not found in `data`.

---

    Code
      tax_range_space_lat(data = NA)
    Condition
      Error in `tax_range_space_lat()`:
      ! `data` must be of class <data.frame>, not `NA`.

---

    Code
      tax_range_space_lat(data = "a")
    Condition
      Error in `tax_range_space_lat()`:
      ! `data` must be of class <data.frame>, not the string "a".

# tax_range_space_con() works

    Code
      tax_range_space_con(data = data.frame())
    Condition
      Error in `tax_range_space_con()`:
      ! `data` must have at least one row.

---

    Code
      tax_range_space_con(data = data.frame(x = 1))
    Condition
      Error in `tax_range_space_con()`:
      ! Column "genus" not found in `data`.

---

    Code
      tax_range_space_con(data = NA)
    Condition
      Error in `tax_range_space_con()`:
      ! `data` must be of class <data.frame>, not `NA`.

---

    Code
      tax_range_space_con(data = "a")
    Condition
      Error in `tax_range_space_con()`:
      ! `data` must be of class <data.frame>, not the string "a".

# tax_range_space_gcd() works

    Code
      tax_range_space_gcd(data = data.frame())
    Condition
      Error in `tax_range_space_gcd()`:
      ! `data` must have at least one row.

---

    Code
      tax_range_space_gcd(data = data.frame(x = 1))
    Condition
      Error in `tax_range_space_gcd()`:
      ! Column "genus" not found in `data`.

---

    Code
      tax_range_space_gcd(data = NA)
    Condition
      Error in `tax_range_space_gcd()`:
      ! `data` must be of class <data.frame>, not `NA`.

---

    Code
      tax_range_space_gcd(data = "a")
    Condition
      Error in `tax_range_space_gcd()`:
      ! `data` must be of class <data.frame>, not the string "a".

# tax_range_space_occ() works

    Code
      tax_range_space_occ(data = data.frame())
    Condition
      Error in `tax_range_space_occ()`:
      ! `data` must have at least one row.

---

    Code
      tax_range_space_occ(data = data.frame(x = 1))
    Condition
      Error in `tax_range_space_occ()`:
      ! Column "genus" not found in `data`.

---

    Code
      tax_range_space_occ(data = NA)
    Condition
      Error in `tax_range_space_occ()`:
      ! `data` must be of class <data.frame>, not `NA`.

---

    Code
      tax_range_space_occ(data = "a")
    Condition
      Error in `tax_range_space_occ()`:
      ! `data` must be of class <data.frame>, not the string "a".

# tax_range_space_*() functions error with unnamed args

    Code
      tax_range_space_lat(data, "genus")
    Condition
      Error in `tax_range_space_lat()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      tax_range_space_lat(data, "genus", "lng")
    Condition
      Error in `tax_range_space_lat()`:
      ! All arguments must be named (except for `data`).
      i Currently, there are 2 arguments that should be named.

---

    Code
      tax_range_space_lat(data, "genus", lng = "lng")
    Condition
      Error in `tax_range_space_lat()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

# argument 'name' works

    Code
      tax_range_space_lat(data = data, name = "nonexistent")
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "nonexistent" not found in `data`.

---

    Code
      tax_range_space_lat(data = nadf, name = "genus")
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "genus" in `data` must not have missing values.

---

    Code
      tax_range_space(data = emptydf, name = "genus")
    Condition
      Error in `tax_range_space()`:
      ! Column "genus" in `data` must not have empty strings or strings with whitespace(s) only.

---

    Code
      tax_range_space(data = emptydf, name = "genus")
    Condition
      Error in `tax_range_space()`:
      ! Column "genus" in `data` must not have empty strings or strings with whitespace(s) only.

# argument 'lng' works

    Code
      tax_range_space_lat(data, lng = "nonexistent")
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "nonexistent" not found in `data`.

---

    Code
      tax_range_space_lat(chardf)
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "lng" in `data` must be of class <numeric>, not <character>.

---

    Code
      tax_range_space_lat(nadf)
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "lng" in `data` must not have missing values.

# argument 'lat' works

    Code
      tax_range_space_lat(data, lat = "nonexistent")
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "nonexistent" not found in `data`.

---

    Code
      tax_range_space_lat(chardf)
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "lat" in `data` must be of class <numeric>, not <character>.

---

    Code
      tax_range_space_lat(nadf)
    Condition
      Error in `tax_range_space_lat()`:
      ! Column "lat" in `data` must not have missing values.

# argument 'spacing' works

    Code
      tax_range_space_occ(data, spacing = "a")
    Condition
      Error in `tax_range_space_occ()`:
      ! `spacing` must be a number, not the string "a".

---

    Code
      tax_range_space_occ(data, spacing = numeric(0))
    Condition
      Error in `tax_range_space_occ()`:
      ! `spacing` must be a number, not an empty numeric vector.

---

    Code
      tax_range_space_occ(data, spacing = NA)
    Condition
      Error in `tax_range_space_occ()`:
      ! `spacing` must be a number, not `NA`.

---

    Code
      tax_range_space_occ(data, spacing = 1:2)
    Condition
      Error in `tax_range_space_occ()`:
      ! `spacing` must be a number, not an integer vector.

# argument 'coords' works

    Code
      tax_range_space_gcd(data, coords = "a")
    Condition
      Error in `tax_range_space_gcd()`:
      ! `coords` must be `TRUE` or `FALSE`, not the string "a".

---

    Code
      tax_range_space_gcd(data, coords = logical(0))
    Condition
      Error in `tax_range_space_gcd()`:
      ! `coords` must be `TRUE` or `FALSE`, not an empty logical vector.

---

    Code
      tax_range_space_gcd(data, coords = NA)
    Condition
      Error in `tax_range_space_gcd()`:
      ! `coords` must be `TRUE` or `FALSE`, not `NA`.

# tax_range_space() is deprecated but still works

    Code
      suppressWarnings(tax_range_space(data, method = c("gcd", "occ")))
    Condition
      Error in `tax_range_space()`:
      ! `method` must be a single string, not a character vector.

---

    Code
      suppressWarnings(tax_range_space(data, method = "test"))
    Condition
      Error in `tax_range_space()`:
      ! `method` must be one of "lat", "con", "gcd", or "occ", not "test".

---

    Code
      suppressWarnings(tax_range_space(data, method = character(0)))
    Condition
      Error in `tax_range_space()`:
      ! `method` must be a single string, not an empty character vector.

---

    Code
      suppressWarnings(tax_range_space(data, method = NA))
    Condition
      Error in `tax_range_space()`:
      ! `method` must be a single string, not `NA`.

---

    Code
      suppressWarnings(tax_range_space(data, method = 1))
    Condition
      Error in `tax_range_space()`:
      ! `method` must be a single string, not the number 1.

---

    Code
      tax_range_space(data)
    Condition
      Warning:
      `tax_range_space()` was deprecated in palaeoverse 2.0.0.
      i Use one of `tax_range_space_con()`, `tax_range_space_lat()`, `tax_range_space_gcd()`, or `tax_range_space_occ()` instead.
      Error in `tax_range_space()`:
      ! All values of column "lat" in `data` must be between -90 and 90.
      i Value(s) outside the range: 100.

