#' Calculate the geographic range of fossil taxa
#'
#' These functions calculate the geographic range of fossil taxa from occurrence
#' data. Geographic range can be calculated in four ways: convex
#' hull, latitudinal range, maximum Great Circle Distance, and the number of
#' occupied equal-area hexagonal grid cells.
#'
#' `r lifecycle::badge("deprecated")` `tax_range_space()` is deprecated, use
#' one of the `tax_range_space_*()` functions instead.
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
NULL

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
  tax_range_space_impl(data, name, lng, lat, method = "con", coords = coords)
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
  tax_range_space_impl(data, name, lng, lat, method = "lat")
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
  tax_range_space_impl(data, name, lng, lat, method = "gcd", coords = coords)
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
  tax_range_space_impl(data, name, lng, lat, method = "occ", spacing = spacing)
}

#' @rdname tax_range_space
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
  lifecycle::deprecate_soft(
    "2.0.0",
    "tax_range_space()",
    details = "Use one of `tax_range_space_con()`, `tax_range_space_lat()`, `tax_range_space_gcd()`, or `tax_range_space_occ()` instead."
  )

  rlang::check_string(method)
  method <- rlang::arg_match(method, values = c("lat", "con", "gcd", "occ"))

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

tax_range_space_impl <- function(
  data,
  name,
  lng,
  lat,
  method,
  spacing = NULL,
  coords = FALSE,
  call = rlang::caller_env()
) {
  # Errors are reported as coming from the exported function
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

  #=== Set-up ===
  unique_taxa <- unique(data[, name, drop = TRUE])
  # Order taxa
  unique_taxa <- sort(unique_taxa)

  #=== convex hull  ===
  if (method == "con") {
    # Generate dataframe for population
    spat_df <- data.frame()
    # Run for loop across unique taxa
    for (i in seq_along(unique_taxa)) {
      taxon <- unique_taxa[i]
      taxon_id <- i
      # Subset taxa
      tmp <- data[which(data[, name, drop = TRUE] == unique_taxa[i]), ]
      # Calculate convex hull
      tmp <- tmp[
        chull(x = tmp[, lng, drop = TRUE], y = tmp[, lat, drop = TRUE]),
        c(lng, lat)
      ]
      # Calculate area of convex hull and convert to km^2
      # Need `as.data.frame()` because `tmp` can be of class `palaeoverse_bin_space`, which
      # doesn't have an S4 method for `areaPolygon()`.
      area <- geosphere::areaPolygon(as.data.frame(tmp)) / 1e+6
      # Round to three decimal places
      area <- round(area, digits = 3)
      tmp <- cbind.data.frame(taxon, taxon_id, tmp, area)
      spat_df <- rbind.data.frame(spat_df, tmp)
    }
    # Remove row names
    row.names(spat_df) <- NULL

    # simplify output?
    if (!coords) {
      spat_df <- spat_df[, -which(colnames(spat_df) %in% c(lng, lat))]
      spat_df <- unique(spat_df)
    }

    return(spat_df)
  }

  #=== Latitudinal range ===
  if (method == "lat") {
    # Generate dataframe for population
    lat_df <- data.frame(
      taxon = unique_taxa,
      taxon_id = seq(1, length(unique_taxa), 1),
      max_lat = rep(NA, length(unique_taxa)),
      min_lat = rep(NA, length(unique_taxa)),
      range_lat = rep(NA, length(unique_taxa))
    )
    # Run for loop across unique taxa
    for (i in seq_along(unique_taxa)) {
      vec <- which(data[, name, drop = TRUE] == unique_taxa[i])
      lat_df$max_lat[i] <- max(data[vec, lat])
      lat_df$min_lat[i] <- min(data[vec, lat])
      lat_df$range_lat[i] <- lat_df$max_lat[i] - lat_df$min_lat[i]
    }
    # Remove row names
    row.names(lat_df) <- NULL

    # Round off values
    lat_df[, c("max_lat", "min_lat", "range_lat")] <- round(
      x = lat_df[, c("max_lat", "min_lat", "range_lat")],
      digits = 3
    )

    # Return dataframe
    return(lat_df)
  }

  #=== Great Circle Distance  ===
  if (method == "gcd") {
    # Generate dataframe for population
    gcd_df <- data.frame()
    # Run for loop across unique taxa
    for (i in seq_along(unique_taxa)) {
      # Unique taxa name
      taxon <- unique_taxa[i]
      # taxon id
      taxon_id <- i
      # Subset df
      tmp <- data[which(data[, name, drop = TRUE] == unique_taxa[i]), ]
      # Calculate GCD matrix using the Haversine method
      vals <- geosphere::distm(
        x = tmp[, c(lng, lat)],
        fun = geosphere::distHaversine
      )
      # Convert to km
      vals <- vals / 10^3
      # Extract location of points with max GCD
      loc <- which(vals == max(vals), arr.ind = TRUE)
      # Get maximum GCD in km
      gcd <- as.numeric(max(vals))
      # Extract coordinates of points
      xy <- data.frame(tmp[loc[1, 1:2], c(lng, lat)])
      # Build dataframe
      tmp <- cbind.data.frame(taxon, taxon_id, xy, gcd)
      gcd_df <- rbind.data.frame(gcd_df, tmp)
    }

    # Remove row names
    row.names(gcd_df) <- NULL

    # Round off values
    gcd_df[, c(lng, lat, "gcd")] <- round(
      x = gcd_df[, c(lng, lat, "gcd")],
      digits = 3
    )

    # simplify output?
    if (!coords) {
      gcd_df <- gcd_df[, -which(colnames(gcd_df) %in% c("lng", "lat"))]
      gcd_df <- unique(gcd_df)
    }

    # Return dataframe
    return(gcd_df)
  }
  #=== Occupied grid cells  ===
  if (method == "occ") {
    # Generate dataframe for population
    oc_df <- data.frame(
      taxon = unique_taxa,
      taxon_id = seq(1, length(unique_taxa), 1),
      n_cells = rep(NA, length(unique_taxa)),
      proportional_occ = rep(NA, length(unique_taxa)),
      spacing = rep(NA, length(unique_taxa))
    )
    # Generate equal area hexagonal grid
    # Which resolution should be used based on input distance/spacing?
    # Use the h3jsr::h3_info_table to calculate resolution
    grid <- h3jsr::h3_info_table[
      which.min(abs(h3jsr::h3_info_table$avg_cendist_km - spacing)),
    ]
    # Add resolution spacing
    oc_df$spacing <- grid$avg_cendist_km
    # Track occupied cells
    tracker <- vector()
    # Run for loop over all unique taxa
    for (i in seq_along(unique_taxa)) {
      # Subset df
      tmp <- data[which(data[, name, drop = TRUE] == unique_taxa[i]), ]
      # Extract cell ID
      n_cells <- suppressMessages(
        h3jsr::point_to_cell(tmp[, c(lng, lat)], res = grid$h3_resolution)
      )
      # Calculate number of unique cells occupied
      oc_df$n_cells[i] <- length(unique(n_cells))
      # Append cells
      tracker <- append(tracker, n_cells)
    }
    # Get proportional occupancy
    oc_df$proportional_occ <- round(
      oc_df$n_cells / length(unique(tracker)),
      digits = 3
    )
    # Return data
    return(oc_df)
  }
}
