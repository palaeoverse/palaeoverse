# as_palaeoverse() errors if provided values don't exist in the data

    Code
      as_palaeoverse(dat, lat = "foo", lng = "long")
    Condition
      Error in `as_palaeoverse()`:
      ! Column "foo" not found in `data`.

---

    Code
      as_palaeoverse(dat, lat = "lat", lng = "foo")
    Condition
      Error in `as_palaeoverse()`:
      ! Column "foo" not found in `data`.

# as_palaeoverse() custom print method works

    Code
      dat2
    Output
        lat long
      1   1    2
      
    Message
      A <data.frame> with 1 row and 2 columns.
      i Attributes:
        * lat: "lat"
        * lng: "long"

---

    Code
      dat2
    Output
        lat lng
      1   1   2
      
    Message
      A <data.frame> with 1 row and 2 columns.
      i Attributes:
        * lat: "lat"
        * lng: "lng"

---

    Code
      dat2
    Output
      # A tibble: 1 x 2
          lat   lng
        <dbl> <dbl>
      1     1     2
      
    Message
      A <data.frame> with 1 row and 2 columns.
      i Attributes:
        * lat: "lat"
        * lng: "lng"

# as_palaeoverse() informs about overwritten attributes

    Code
      dat2 <- as_palaeoverse(dat, lat = "lat2", lng = "lng")
    Message
      i Overwriting attribute set in a previous `as_palaeoverse()` call: `lat`.

---

    Code
      dat2 <- as_palaeoverse(dat, lat = "lat2", lng = "lng2")
    Message
      i Overwriting attributes set in a previous `as_palaeoverse()` call: `lat` and `lng`.

# args must be named

    Code
      as_palaeoverse(dat, "foo")
    Condition
      Error in `as_palaeoverse()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      as_palaeoverse(dat, "foo", lat = "bar")
    Condition
      Error in `as_palaeoverse()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

---

    Code
      as_palaeoverse(data = dat, "foo", lat = "bar")
    Condition
      Error in `as_palaeoverse()`:
      ! All arguments must be named (except for `data`).
      i Currently, there is 1 argument that should be named.

