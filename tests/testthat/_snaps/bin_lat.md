# bin_lat errors with unnamed args

    Code
      bin_lat(tetrapods, bins)
    Condition
      Error in `bin_lat()`:
      ! All arguments must be named.
      i Currently, there are 2 arguments that should be named.

---

    Code
      bin_lat(data = tetrapods, bins)
    Condition
      Error in `bin_lat()`:
      ! All arguments must be named.
      i Currently, there is 1 argument that should be named.

---

    Code
      bin_lat(tetrapods, bins, "lat")
    Condition
      Error in `bin_lat()`:
      ! All arguments must be named.
      i Currently, there are 3 arguments that should be named.

---

    Code
      bin_lat(tetrapods, bins, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! All arguments must be named.
      i Currently, there are 2 arguments that should be named.

# bin_lat error handling

    Code
      bin_lat(data = 2, bins = bins, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! `data` must be of class <data.frame>, not the number 2.

---

    Code
      bin_lat(data = data, bins = 2, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! `bins` must be of class <data.frame>, not the number 2.

---

    Code
      bin_lat(data = data, bins = bins, lat = "plat")
    Condition
      Error in `bin_lat()`:
      ! Column "plat" not found in `data`.

---

    Code
      bin_lat(data = data, bins = bins2, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! Column "bin" not found in `bins`.

---

    Code
      bin_lat(data = data, bins = bins2, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! Column "min" not found in `bins`.

---

    Code
      bin_lat(data = data, bins = bins2, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! Column "max" not found in `bins`.

---

    Code
      bin_lat(data = data, bins = bins, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! Column "lat" in `data` must not have missing values.

---

    Code
      bin_lat(data = data, bins = bins, lat = "lat")
    Condition
      Error in `bin_lat()`:
      ! All values of column "lat" in `data` must be between -90 and 90.
      i Value(s) outside the range: 91.

# bin_lat() uses info set in as_palaeoverse()

    Code
      bin_lat(data = dat, bins = bins)
    Condition
      Error in `bin_lat()`:
      ! Column "lat" not found in `data`.

---

    Code
      bin_lat(data = dat, bins = bins, lat = "another_lat")
    Message
      i Using `lat = "another_lat"` instead of `lat = "my_lat"` set in `as_palaeoverse()`.
    Condition
      Error in `bin_lat()`:
      ! Column "another_lat" not found in `data`.

---

    Code
      bin_lat(data = dat, bins = bins)
    Condition
      Error in `bin_lat()`:
      ! Column "lat" not found in `data`.

# bin_lat() informs about overwritten columns

    Code
      out <- bin_lat(data = data, bins = bins)
    Message
      Overwriting columns "lat_bin" and "lat_mid".

