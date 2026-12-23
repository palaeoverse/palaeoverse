#' Calculate the geographic range of fossil taxa
#'
#' @description
#' These functions calculate the geographic range of fossil taxa from occurrence
#' data. Geographic range can be calculated in four ways: convex
#' hull, latitudinal range, maximum Great Circle Distance, and the number of
#' occupied equal-area hexagonal grid cells.
#'
#' `r lifecycle::badge("deprecated")` `tax_range_space()` is deprecated, use
#' one of the other `tax_range_space_*()` functions instead.
#'
#' @param data \code{dataframe}. A dataframe of fossil occurrences. This
#'   dataframe should contain at least three columns: names of taxa, longitude
#'   and latitude (see `name`, `lng`, and `lat` arguments).
#' @param name \code{character}. The name of the column you wish to be treated
#'   as the input names (e.g. "species" or "genus"). NA data should be removed
#'   prior to function call.
#' @param lng \code{character}. The name of the column you wish to be treated
#'   as the input longitude (e.g. "lng" or "p_lng"). NA data should be removed
#'   prior to function call.
#' @param lat \code{character}. The name of the column you wish to be treated
#'   as the input latitude (e.g. "lat" or "p_lat"). NA data should be removed
#'   prior to function call.
#' @param method \code{character}. How should geographic range be calculated
#'   for each taxon in `data`? Four options exist: "con", "lat", "gcd", and
#'   "occ". This calls the corresponding `tax_range_space_*()` function.
#' @param spacing \code{numeric}. The desired spacing (in km) between the
#'   center of adjacent grid cells. The default is 100.
#' @param coords \code{logical}. Should the output coordinates be returned?
#'
#' @return A \code{dataframe} with method-specific columns:
#' - For `tax_range_space_con()`, a \code{dataframe} with each unique taxa (`taxon`)
#' and taxon ID (`taxon_id`) by convex hull coordinate (`lng` & `lat`)
#' combination, and area (`area`) in
#' km\ifelse{html}{\out{<sup>2</sup>}}{\eqn{^2}} is returned.
#' - For `tax_range_space_lat()`, a \code{dataframe} with unique taxa (`taxon`),
#' taxon ID (`taxon_id`), maximum latitude of occurrence (`max_lat`),
#' minimum latitude of occurrence (`min_lat`), and latitudinal
#' range (`range_lat`) is returned.
#' - For `tax_range_space_gcd()`, a \code{dataframe} with each unique taxa (`taxon`)
#' and taxon ID (`taxon_id`) by coordinate combination (`lng` & `lat`) of the
#' two most distant points, and the Great Circle Distance (`gcd`) between
#' these points in km is returned.
#' - For `tax_range_space_occ()`, a \code{dataframe} with unique taxa (`taxon`), taxon
#' ID (`taxon_id`), the number of occupied cells (`n_cells`), proportion of
#' occupied cells from all occupied by occurrences (`proportional_occ`),
#' and the spacing between cells (`spacing`) in km is returned. Note: the number
#' of occupied cells and proportion of occupied cells is highly dependent on
#' the user-defined `spacing.`
#' For `tax_range_space_con()`, `tax_range_space_lat()` and
#' `tax_range_space_gcd()`, values of zero indicate that the
#' respective taxon is a singleton (i.e. represented by only one occurrence).
#'
#' @details Four commonly applied approaches (Darroch et al. 2020)
#' are available for calculating ranges:
#' - Convex hull: `tax_range_space_con()` calculates the geographic range of taxa
#' using a convex hull for each taxon in `data`, and calculates the area of
#' the convex hull (in km\ifelse{html}{\out{<sup>2</sup>}}{\eqn{^2}}) using
#' \code{\link[geosphere:areaPolygon]{geosphere::areaPolygon()}}. The
#' convex hull method works by creating a polygon that encompasses all
#' occurrence points of the taxon.
#' - Latitudinal: `tax_range_space_lat()` calculates the palaeolatitudinal
#' range of a taxon. It does so for each taxon in `data` by finding their
#' maximum and minimum latitudinal occurrence (from input `lat`).
#' The palaeolatitudinal range of each taxon is also calculated (i.e. the
#' difference between the minimum and maximum latitude).
#' - Maximum Great Circle Distance: `tax_range_space_gcd()` calculates the maximum
#' Great Circle Distance between occurrences for each taxon in `data`. It does
#' so using \code{\link[geosphere:distHaversine]{geosphere::distHaversine()}}.
#' This function calculates Great Circle Distance using the Haversine method
#' with the radius of the Earth set to the 6378.137 km.
#' Great Circle Distance represents the shortest distance between two
#' points on the surface of a sphere. This is different from Euclidean Distance,
#' which represents the distance between two points on a plane.
#' - Occupied cells: `tax_range_space_occ()` calculates the number and proportion of
#' occupied equal-area grid cells. It does so using discrete hexagonal grids
#' via the \code{\link[h3jsr]{h3jsr}} package. This package relies on
#' [Uber's H3](https://h3geo.org/docs/) library, a geospatial indexing system
#' that partitions the world into hexagonal cells. In H3, 16 different
#' resolutions are available
#' ([see here](https://h3geo.org/docs/core-library/restable/)).
#' In the implementation of `tax_range_space_occ()`, the resolution is
#' defined by the user-input `spacing` which represents the distance between
#' the centroid of adjacent cells. Using this distance, the function identifies
#' which resolution is most similar to the input `spacing`, and uses this
#' resolution.
#'
#' @section Reference(s):
#' Darroch, S. A., Casey, M. M., Antell, G. S., Sweeney, A., & Saupe, E. E.
#' (2020). High preservation potential of paleogeographic range size
#' distributions in deep time. The American Naturalist, 196(4), 454-471.
#'
#' @section Developer(s):
#' Lewis A. Jones
#' @section Reviewer(s):
#' Bethany Allen & Christopher D. Dean
#' @importFrom geosphere areaPolygon
#' @importFrom grDevices chull
#' @importFrom geosphere distm distHaversine
#' @importFrom h3jsr point_to_cell
#' @examples
#' # Grab internal data
#' data <- tetrapods[1:100, ]
#' # Remove NAs
#' data <- subset(data, !is.na(genus))
#' # Convex hull
#' ex1 <- tax_range_space_con(data = data, name = "genus")
#' # Latitudinal range
#' ex2 <- tax_range_space_lat(data = data, name = "genus")
#' # Great Circle Distance
#' ex3 <- tax_range_space_gcd(data = data, name = "genus")
#' # Occupied grid cells
#' ex4 <- tax_range_space_occ(data = data, name = "genus", spacing = 500)
#' # Convex hull with coordinates
#' ex5 <- tax_range_space_con(data = data, name = "genus", coords = TRUE)
#' @name tax_range_space
#' @export
tax_range_space <- function(
  data,
  name = "genus",
  lng = "lng",
  lat = "lat",
  method = "lat",
  spacing = 100,
  coords = FALSE
) {
  ensure_args_are_named(exceptions = "data")
  lifecycle::deprecate_warn(
    "2.0.0",
    "tax_range_space()",
    details = "Use one of `tax_range_space_con()`, `tax_range_space_lat()`, `tax_range_space_gcd()`, or `tax_range_space_occ()` instead.",
    always = TRUE
  )

  rlang::check_string(method)
  method <- rlang::arg_match(method, values = c("lat", "con", "gcd", "occ"))

  check_tax_range_space_args(data, name = name, lng = lng, lat = lat)

  switch(
    method,
    con = tax_range_space_con(
      data,
      name = name,
      lng = lng,
      lat = lat,
      coords = coords
    ),
    lat = tax_range_space_lat(data, name = name, lng = lng, lat = lat),
    gcd = tax_range_space_gcd(
      data,
      name = name,
      lng = lng,
      lat = lat,
      coords = coords
    ),
    occ = tax_range_space_occ(
      data,
      name = name,
      lng = lng,
      lat = lat,
      spacing = spacing
    )
  )
}

#' @rdname tax_range_space
#' @export
tax_range_space_con <- function(
  data,
  name = "genus",
  lng = "lng",
  lat = "lat",
  coords = FALSE
) {
  ensure_args_are_named(exceptions = "data")
  rlang::check_bool(coords)
  check_tax_range_space_args(data, name = name, lng = lng, lat = lat)

  unique_taxa <- sort(unique(data[[name]]))
  # split() automatically sorts by `name`
  rows_by_taxon <- split(seq_len(nrow(data)), data[[name]], drop = TRUE)

  # Rows of the convex hull of each taxon
  hull_rows <- lapply(rows_by_taxon, function(rows) {
    rows[chull(x = data[[lng]][rows], y = data[[lat]][rows])]
  })
  # Area of each convex hull, converted to km^2
  area <- vapply(
    hull_rows,
    function(rows) {
      # Need `as.data.frame()` because `data` can be of class
      # `palaeoverse_bin_space`, which doesn't have an S4 method for
      # `areaPolygon()`.
      hull <- as.data.frame(data[rows, c(lng, lat), drop = FALSE])
      geosphere::areaPolygon(hull) / 1e+6
    },
    numeric(1)
  )
  n_rows <- lengths(hull_rows)

  spat_df <- cbind.data.frame(
    taxon = rep(unique_taxa, n_rows),
    taxon_id = rep(seq_along(unique_taxa), n_rows),
    data[unlist(hull_rows), c(lng, lat), drop = FALSE],
    area = rep(round(unname(area), digits = 3), n_rows)
  )
  # Remove row names
  row.names(spat_df) <- NULL

  # simplify output?
  if (!coords) {
    spat_df <- spat_df[, -which(colnames(spat_df) %in% c(lng, lat))]
    spat_df <- unique(spat_df)
  }

  return(spat_df)
}

#' @rdname tax_range_space
#' @export
tax_range_space_lat <- function(
  data,
  name = "genus",
  lng = "lng",
  lat = "lat"
) {
  ensure_args_are_named(exceptions = "data")
  check_tax_range_space_args(data, name = name, lng = lng, lat = lat)

  unique_taxa <- sort(unique(data[[name]]))
  lat_by_taxon <- split(data[[lat]], data[[name]], drop = TRUE)

  max_lat <- unname(vapply(lat_by_taxon, max, numeric(1)))
  min_lat <- unname(vapply(lat_by_taxon, min, numeric(1)))

  return(
    data.frame(
      taxon = unique_taxa,
      taxon_id = seq(1, length(unique_taxa), 1),
      max_lat = round(max_lat, digits = 3),
      min_lat = round(min_lat, digits = 3),
      range_lat = round(max_lat - min_lat, digits = 3)
    )
  )
}

#' @rdname tax_range_space
#' @export
tax_range_space_gcd <- function(
  data,
  name = "genus",
  lng = "lng",
  lat = "lat",
  coords = FALSE
) {
  ensure_args_are_named(exceptions = "data")
  rlang::check_bool(coords)
  check_tax_range_space_args(data, name = name, lng = lng, lat = lat)

  unique_taxa <- sort(unique(data[[name]]))
  rows_by_taxon <- split(seq_len(nrow(data)), data[[name]], drop = TRUE)

  max_dist <- lapply(rows_by_taxon, function(rows) {
    # Calculate GCD matrix using the Haversine method, in km
    vals <- geosphere::distm(
      x = data[rows, c(lng, lat), drop = FALSE],
      fun = geosphere::distHaversine
    ) /
      10^3
    gcd <- max(vals)
    # Rows of the two points with max GCD
    loc <- which(vals == gcd, arr.ind = TRUE)
    list(rows = rows[loc[1, 1:2]], gcd = gcd)
  })
  pair_rows <- unlist(lapply(max_dist, `[[`, "rows"))
  gcd <- vapply(max_dist, `[[`, numeric(1), "gcd")

  # Build the output once, rather than appending to it for each taxon. There
  # are two rows per taxon, one for each of the two most distant points.
  gcd_df <- cbind.data.frame(
    taxon = rep(unique_taxa, each = 2),
    taxon_id = rep(seq_along(unique_taxa), each = 2),
    data[pair_rows, c(lng, lat), drop = FALSE],
    gcd = rep(unname(gcd), each = 2)
  )

  # Remove row names
  row.names(gcd_df) <- NULL

  # Round off values
  gcd_df[, c(lng, lat, "gcd")] <- round(
    x = gcd_df[, c(lng, lat, "gcd")],
    digits = 3
  )

  # simplify output?
  if (!coords) {
    gcd_df <- gcd_df[, -which(colnames(gcd_df) %in% c(lng, lat))]
    gcd_df <- unique(gcd_df)
  }

  return(gcd_df)
}

#' @rdname tax_range_space
#' @export
tax_range_space_occ <- function(
  data,
  name = "genus",
  lng = "lng",
  lat = "lat",
  spacing = 100
) {
  ensure_args_are_named(exceptions = "data")
  rlang::check_number_decimal(spacing)
  check_tax_range_space_args(data, name = name, lng = lng, lat = lat)

  unique_taxa <- sort(unique(data[[name]]))

  # Generate equal area hexagonal grid
  # Which resolution should be used based on input distance/spacing?
  # Use the h3jsr::h3_info_table to calculate resolution
  grid <- h3jsr::h3_info_table[
    which.min(abs(h3jsr::h3_info_table[["avg_cendist_km"]] - spacing)),
  ]
  # Get the cell ID of all occurrences
  cells <- suppressMessages(
    h3jsr::point_to_cell(
      data[, c(lng, lat)],
      res = grid[["h3_resolution"]]
    )
  )
  # Number of unique cells occupied by each taxon
  n_cells <- vapply(
    split(cells, data[[name]], drop = TRUE),
    function(x) length(unique(x)),
    integer(1)
  )
  n_cells <- unname(n_cells)

  return(
    data.frame(
      taxon = unique_taxa,
      taxon_id = seq(1, length(unique_taxa), 1),
      n_cells = n_cells,
      proportional_occ = round(n_cells / length(unique(cells)), digits = 3),
      spacing = grid[["avg_cendist_km"]]
    )
  )
}

check_tax_range_space_args <- function(
  data,
  name,
  lng,
  lat,
  call = rlang::caller_env()
) {
  # Errors are reported as coming from the exported function. Without this line,
  # error messages would report `check_tax_range_space_args()`.
  rlang::local_error_call(call)

  check_data_frame(data)

  check_column_presence(data, name)
  check_column_presence(data, lng)
  check_column_presence(data, lat)

  check_na(data, name)
  check_na(data, lat)
  check_na(data, lng)

  check_class(data, lat, "numeric")
  check_class(data, lng, "numeric")
  check_range(data, lat, -90, 90)
  check_range(data, lng, -180, 180)
}
