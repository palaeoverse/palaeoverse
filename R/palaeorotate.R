#' Palaeorotate fossil occurrences
#'
#' @description
#' These functions estimate palaeocoordinates for fossil occurrence data
#' (i.e. reconstruct the geographic distribution of organisms'
#' remains at time of deposition). Each occurrence is assigned
#' palaeocoordinates based on its current geographic position and age
#' estimate.
#'
#' `r lifecycle::badge("deprecated")` `palaeorotate()` is deprecated, use
#' `palaeorotate_point()` or `palaeorotate_grid()` instead.
#'
#' @param data \code{data.frame}. Fossil occurrences to be
#'   palaeogeographically reconstructed. \code{data} should contain columns
#'   with longitudinal and latitudinal coordinates, as well as age estimates.
#'   The age of rotation should be supplied in millions of years before
#'   present.
#' @param lng \code{character}. The name of the column you wish to be treated
#'   as longitude (defaults to "lng").
#' @param lat \code{character}. The name of the column you wish to be treated
#'   as latitude (defaults to "lat").
#' @param age \code{character}. The name of the column you wish to be treated
#'   as the age for rotation (defaults to "age").
#' @param model \code{character}. The name(s) of the Global Plate Model(s)
#'   to be used to reconstruct palaeocoordinates. See details for available
#'   models.
#' @param method \code{character}. Method used to calculate palaeocoordinates
#'   for fossil occurrences: "point" (default) or "grid". This calls the
#'   corresponding `palaeorotate_*()` function.
#' @param uncertainty \code{logical}. Should the uncertainty in
#'   palaeogeographic reconstructions be returned? If set to TRUE (default),
#'   the palaeolatitudinal range and maximum geographic distance (in km)
#'   between output palaeocoordinates are calculated. This argument is only
#'   relevant if more than one Global Plate Model is specified in `model`.
#' @param round \code{numeric}. Numeric value indicating the number of decimal
#'   places `lng`, `lat` and `age` should be rounded to. This functionality is
#'   mostly relevant for `palaeorotate_point()`. Rounding can speed up
#'   palaeorotation by reducing the number of unique coordinate pairs.
#'   Defaults to a value of 3. If no rounding is desired, set this value to
#'   `NULL`.
#'
#' @return A \code{data.frame} containing the original input occurrence
#'   `data.frame` and the reconstructed coordinates (i.e. "p_lng", "p_lat").
#'   `palaeorotate_grid()` also returns the age of rotation ("rot_age") and the
#'   reference coordinates rotated ("rot_lng" and "rot_lat"). If only one
#'   model is requested, a column containing the rotation model used
#'   ("rot_model") is also appended. Otherwise, the name of each model is
#'   appended to the name of each column containing palaeocoordinates (e.g.
#'   "p_lng_GOLONKA"). If `uncertainty` is set to `TRUE`, the
#'   palaeolatitudinal range ("range_p_lat") and the maximum geographic
#'   distance ("max_dist") in km between palaeocoordinates will also be
#'   returned (the latter calculated via \code{\link[geosphere]{distGeo}}).
#'
#' @details Palaeocoordinates can be estimated using two different
#'   approaches (methods):
#'
#' - Reconstruction files: `palaeorotate_grid()` uses reconstruction files from
#' Jones & Domeier (2024) to spatiotemporally link present-day geographic
#' coordinates and age estimates with a discrete global grid rotated at one
#' million-year time steps throughout the Phanerozoic (540--0 Ma). Here,
#' resolution 3 (~119 km spacing) of the reconstruction files is used. All
#' files, and the process used to generate them, are available and documented
#' in Jones & Domeier (2024). If fine-scale spatial analyses are being
#' conducted, use of `palaeorotate_point()` (see GPlates API below) may be
#' preferred (particularly if occurrences are close to plate boundaries). When
#' using `palaeorotate_grid()`, coordinates within the same grid cell will be
#' assigned equivalent palaeocoordinates due to spatial aggregation. However,
#' this approach enables efficient estimation of the past distribution of
#' fossil occurrences. Note: each reconstruction file is ~45 MB in size.
#'
#' - GPlates API: `palaeorotate_point()` uses the [GPlates Web Service](
#' https://gwsdoc.gplates.org) to reconstruct palaeocoordinates for point
#' data. It is slower than `palaeorotate_grid()` if many unique time
#' intervals exist in your dataset. However, it provides palaeocoordinates
#' with higher precision.
#'
#' Available models and timespan for each method:
#' - "MERDITH2021" (Merdith et al., 2021)
#'   - 0--1000 Ma (point)
#'   - 0--540 Ma (grid)
#' - "TorsvikCocks2017" (Torsvik and Cocks, 2016)
#'   - 0--540 Ma (point/grid)
#' - "PALEOMAP" (Scotese, 2016)
#'   - 0--1100 Ma (point)
#'   - 0--540 Ma (grid)
#' - "MATTHEWS2016_pmag_ref"  (Matthews et al., 2016)
#'   - 0--410 Ma (grid/point)
#' - "GOLONKA" (Wright et al., 2013)
#'   - 0--540 Ma (grid/point)
#'
#' @section References:
#'
#'- Jones, L.A., Domeier, M. A Phanerozoic gridded dataset for palaeogeographic
#'  reconstructions. Sci Data 11, 710 (2024). \doi{10.1038/s41597-024-03468-w}.
#'
#' - Matthews, K.J., Maloney, K.T., Zahirovic, S., Williams, S.E., Seton, M.,
#'   and Müller, R.D. (2016). Global plate boundary evolution and kinematics
#'   since the late Paleozoic. Global and Planetary Change, 146, 226-250.
#'   \doi{10.1016/j.gloplacha.2016.10.002}.
#'
#' - Merdith, A., Williams, S.E., Collins, A.S., Tetley, M.G., Mulder, J.A.,
#'   Blades, M.L., Young, A., Armistead, S.E., Cannon, J., Zahirovic, S.,
#'   Müller. R.D. (2021). Extending full-plate tectonic models into deep time:
#'   Linking the Neoproterozoic and the Phanerozoic. Earth-Science Reviews,
#'   214(103477). \doi{10.1016/j.earscirev.2020.103477}.
#'
#' - Scotese, C., & Wright, N. M. (2018). PALEOMAP Paleodigital Elevation Models
#'   (PaleoDEMs) for the Phanerozoic. [PALEOMAP Project](
#'   https://www.earthbyte.org/paleodem-resource-scotese-and-wright-2018/).
#'
#' - Torsvik, T. H. & Cocks, L. R. M. Earth History and Palaeogeography.
#'   Cambridge University Press, 2016.
#'
#' - Wright, N., Zahirovic, S., Müller, R. D., & Seton, M. (2013). Towards
#'   community-driven paleogeographic reconstructions: integrating open-access
#'   paleogeographic and paleobiology data with plate tectonics. Biogeosciences,
#'   10(3), 1529-1541. \doi{10.5194/bg-10-1529-2013}.
#'
#' See [GPlates documentation](https://gwsdoc.gplates.org/reconstruction)
#' for additional information and details.
#'
#' @section Developer(s):
#'   Lewis A. Jones
#' @section Reviewer(s):
#'   Kilian Eichenseer, Lucas Buffan & Will Gearty
#' @importFrom geosphere distm distGeo
#' @importFrom h3jsr point_to_cell cell_to_point
#' @importFrom sf st_as_sf st_coordinates
#' @importFrom pbapply pblapply
#' @importFrom httr RETRY content stop_for_status write_disk
#' @importFrom curl nslookup
#' @importFrom stats na.omit
#' @examples
#' \dontrun{
#' #Generic example with a few occurrences
#' data <- data.frame(lng = c(2, -103, -66),
#'                 lat = c(46, 35, -7),
#'                 age = c(88, 125, 200))
#'
#' #Calculate palaeocoordinates using reconstruction files
#' ex1 <- palaeorotate_grid(data = data)
#'
#' #Calculate palaeocoordinates using the GPlates API
#' ex2 <- palaeorotate_point(data = data)
#'
#' #Calculate uncertainity in palaeocoordinates from models
#' ex3 <- palaeorotate_grid(data = data,
#'                          model = c("MERDITH2021",
#'                                    "GOLONKA",
#'                                    "PALEOMAP"),
#'                          uncertainty = TRUE)
#'
#' #Now with some real fossil occurrence data!
#'
#' #Grab some data from the Paleobiology Database
#' data(tetrapods)
#'
#' #Assign midpoint age of fossil occurrence data for reconstruction
#' tetrapods$age <- (tetrapods$max_ma + tetrapods$min_ma)/2
#'
#' #Rotate the data
#' ex3 <- palaeorotate_point(data = tetrapods)
#'
#' #Calculate uncertainity in palaeocoordinates from models
#' ex4 <- palaeorotate_point(data = tetrapods,
#'                           model = c("MERDITH2021",
#'                                     "GOLONKA",
#'                                     "PALEOMAP"),
#'                           uncertainty = TRUE)
#' }
#' @name palaeorotate
#' @export
palaeorotate <- function(
  data,
  lng = "lng",
  lat = "lat",
  age = "age",
  model = "MERDITH2021",
  method = "point",
  uncertainty = TRUE,
  round = 3
) {
  ensure_args_are_named(exceptions = "data")
  lifecycle::deprecate_warn(
    "2.0.0",
    "palaeorotate()",
    details = "Use `palaeorotate_point()` or `palaeorotate_grid()` instead.",
    always = TRUE
  )

  rlang::check_string(method)
  method <- rlang::arg_match(method, values = c("point", "grid"))

  check_palaeorotate_args(data, lng, lat, age, model, uncertainty, round)

  switch(
    method,
    point = palaeorotate_point(
      data,
      lng = lng,
      lat = lat,
      age = age,
      model = model,
      uncertainty = uncertainty,
      round = round
    ),
    grid = palaeorotate_grid(
      data,
      lng = lng,
      lat = lat,
      age = age,
      model = model,
      uncertainty = uncertainty,
      round = round
    )
  )
}

#' @rdname palaeorotate
#' @export
palaeorotate_grid <- function(
  data,
  lng = "lng",
  lat = "lat",
  age = "age",
  model = "MERDITH2021",
  uncertainty = TRUE,
  round = 3
) {
  ensure_args_are_named(exceptions = "data")
  model <- check_palaeorotate_args(
    data,
    lng,
    lat,
    age,
    model,
    uncertainty,
    round
  )

  # This is used in error messages to report in which function call the error occurred. We save it
  # here so that we don't need to use e.g. `rlang::caller_env(4)` when running `cli::cli_abort()`
  # in `tryCatch()`.
  caller_env <- rlang::current_env()

  # If only one model selected, add column of model name
  if (length(model) == 1) {
    data$rot_model <- model
  }

  # Should coordinates be rounded off?
  if (!is.null(round)) {
    data[, c(lng, lat, age)] <- round(
      data[, c(lng, lat, age)],
      digits = round
    )
  }

  # Check Zenodo (or user) is online
  tryCatch(
    {
      nslookup("zenodo.org")
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "Zenodo is not available.",
          "i" = "Either the website is down or you are not connected to the internet."
        ),
        call = caller_env
      )
    }
  )
  # Get temp directory and download files
  files <- tempdir()
  # Reconstruction files
  rot_files <- list(
    BASE = paste0(
      RETRY("HEAD", "https://zenodo.org/record/7390065")$url,
      "/files/"
    ),
    MERDITH2021 = "MERDITH2021.RDS",
    PALEOMAP = "PALEOMAP.RDS",
    TorsvikCocks2017 = "TorsvikCocks2017.RDS",
    GOLONKA = "GOLONKA.RDS",
    MATTHEWS2016_pmag_ref = "MATTHEWS2016_pmag_ref.RDS"
  )
  # Rotations files to download
  nme <- names(rot_files[model])
  # Already downloaded check
  nme <- nme[which(!file.exists(paste0(files, "/", nme, ".RDS")))]
  if (length(nme) != 0) {
    for (f in nme) {
      # Generate download link
      dl <- paste0(rot_files$BASE, rot_files[f], sep = "")
      # Download file
      stat <- RETRY(
        "GET",
        url = dl,
        write_disk(paste0(files, "/", f, ".RDS"))
      )
      stop_for_status(stat, task = "download rotation file")
    }
  }
  # Calculate rotation ages for data
  data$rot_age <- round(data[, age, drop = TRUE], digits = 0)

  # Set-up
  # Convert to sf object and add CRS
  data_sf <- st_as_sf(
    x = data,
    coords = c(lng, lat),
    remove = FALSE,
    crs = "EPSG:4326"
  )

  # Match points with cells
  h3 <- point_to_cell(
    input = data_sf,
    res = 3, # Grid resolution
    simple = TRUE
  )
  # Get coordinates for h3 cell
  xy <- st_coordinates(cell_to_point(h3_address = h3, simple = TRUE))
  # Create df
  xy <- data.frame(h3 = h3, rot_lng = xy[, 1], rot_lat = xy[, 2])
  # Bind rotation coordinates
  data <- cbind.data.frame(data, xy)
  # Assign model coordinates
  for (m in model) {
    # Load reconstruction files
    assign("prm", readRDS(paste0(files, "/", m, ".RDS")))
    # Update lng/lat columns names for indexing
    colnames(prm)[which(colnames(prm) %in% c("lng", "lat"))] <-
      c("lng_0", "lat_0")
    # Extract coordinates
    row_match <- match(x = data$h3, table = prm$h3)

    p_lng <- sapply(seq_len(nrow(data)), function(i) {
      prm[row_match[i], c(paste0("lng_", data$rot_age[i]))]
    })

    p_lat <- sapply(seq_len(nrow(data)), function(i) {
      prm[row_match[i], c(paste0("lat_", data$rot_age[i]))]
    })

    # Replace NULL values
    rpl <- which(unlist(lapply(p_lng, is.null)))
    if (length(rpl) != 0) {
      p_lng[rpl] <- NA
      p_lat[rpl] <- NA
    }
    # Assign to columns
    if (length(model) > 1) {
      data[, paste0("p_lng_", m)] <- unlist(p_lng)
      data[, paste0("p_lat_", m)] <- unlist(p_lat)
    } else {
      data$p_lng <- unlist(p_lng)
      data$p_lat <- unlist(p_lat)
    }
  }
  # Drop h3 column
  data <- data[, -which(colnames(data) == "h3")]

  data <- add_palaeorotate_uncertainty(data, model, uncertainty, round)
  warn_missing_palaeocoordinates(data, model)
  data
}

#' @rdname palaeorotate
#' @export
palaeorotate_point <- function(
  data,
  lng = "lng",
  lat = "lat",
  age = "age",
  model = "MERDITH2021",
  uncertainty = TRUE,
  round = 3
) {
  ensure_args_are_named(exceptions = "data")
  model <- check_palaeorotate_args(
    data,
    lng,
    lat,
    age,
    model,
    uncertainty,
    round
  )

  # This is used in error messages to report in which function call the error occurred. We save it
  # here so that we don't need to use e.g. `rlang::caller_env(4)` when running `cli::cli_abort()`
  # in `tryCatch()`.
  caller_env <- rlang::current_env()

  # If only one model selected, add column of model name
  if (length(model) == 1) {
    data$rot_model <- model
  }

  # Should coordinates be rounded off?
  if (!is.null(round)) {
    data[, c(lng, lat, age)] <- round(
      data[, c(lng, lat, age)],
      digits = round
    )
  }
  # Unique localities for rotating
  coords <- unique(data[, c(lng, lat, age)])
  # Add columns for populating
  uni_ages <- unique(coords[, age, drop = TRUE])

  # Check GPlates Web Service (or user) is online
  tryCatch(
    {
      nslookup("gws.gplates.org")
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "GPlates Web Service is not available.",
          "i" = "Either the website is down or you are not connected to the internet."
        ),
        call = caller_env
      )
    }
  )
  # Define root
  pbase <- "https://gws.gplates.org/reconstruct/reconstruct_points/"
  # Setup query structure
  query <- list(
    time = NULL,
    lons = NULL,
    lats = NULL,
    model = NULL,
    anchor_plate_id = 0,
    return_null_points = TRUE
  )
  query <- list(
    MERDITH2021 = query,
    PALEOMAP = query,
    TorsvikCocks2017 = query,
    MATTHEWS2016_pmag_ref = query,
    GOLONKA = query
  )
  # Define GPlates model names
  query[["MERDITH2021"]]$model <- "MERDITH2021"
  query[["PALEOMAP"]]$model <- "PALEOMAP"
  query[["TorsvikCocks2017"]]$model <- "TorsvikCocks2017"
  # anchor plate id 1 required for palaeomagnetic reference frame
  query$TorsvikCocks2017$anchor_plate_id <- 1
  query[["MATTHEWS2016_pmag_ref"]]$model <- "MATTHEWS2016_pmag_ref"
  query[["GOLONKA"]]$model <- "GOLONKA"
  # Define maximum chunk size for API calls
  chunks <- 300
  # Set-up matching for later merge
  coords$match <- paste0(
    coords[, lng, drop = TRUE],
    "_",
    coords[, lat, drop = TRUE],
    "_",
    coords[, age, drop = TRUE]
  )
  data$match <- paste0(
    data[, lng, drop = TRUE],
    "_",
    data[, lat, drop = TRUE],
    "_",
    data[, age, drop = TRUE]
  )
  # Prepare points query
  # Split dataframe by age
  coord_list <- split(x = coords, f = coords[, age, drop = TRUE])
  # Split by chunk size
  list_size <- lapply(coord_list, nrow)
  subsplit <- names(which(list_size > chunks))
  for (i in subsplit) {
    tmp <- coord_list[[i]]
    coord_list[[i]] <- split(
      x = tmp,
      f = ceiling(seq_len(nrow(tmp)) / chunks)
    )
  }
  # Run across models
  multi_model <- lapply(model, function(m) {
    # Inform user which model is running
    cli::cli_inform(m)
    # Run across unique ages
    rotations <- pblapply(X = uni_ages, function(i) {
      # Subset to age of interest
      if (is.data.frame(coord_list[[as.character(i)]])) {
        tmp <- coord_list[as.character(i)]
      } else {
        tmp <- coord_list[[as.character(i)]]
      }
      # Build requests
      request <- lapply(tmp, function(x) {
        req <- query[[m]]
        req$time <- i
        req$model <- m
        req$lats <- paste(x[[lat]], sep = ",", collapse = ",")
        req$lons <- paste(x[[lng]], sep = ",", collapse = ",")
        return(req)
      })
      # Call API and extract coordinates
      rots <- lapply(request, function(x) {
        # Avoid overwhelming server (a recent issue?)
        Sys.sleep(1)
        coords <- RETRY("GET", url = pbase, query = x, terminate_on = c(400))
        # If occurrences exceeds age of model
        if (coords$status_code == 400) {
          coords <- vector("list", nrow(tmp[[1]]))
        } else {
          coords <- content(x = coords, as = "parsed")$coordinates
        }
        # Replace NULL values
        rpl <- sapply(coords, is.null)
        if (any(rpl)) {
          rpl <- which(rpl)
          for (r in rpl) {
            coords[[r]] <- list(NA, NA)
          }
        }
        xy <- do.call(rbind.data.frame, coords)
        colnames(xy) <- c("x", "y")
        xy
      })
      # Bind data
      rots <- do.call(rbind.data.frame, rots)
      # Set col names if more than one model requested
      if (length(model) > 1) {
        colnames(rots) <- c(paste0("p_lng_", m), paste0("p_lat_", m))
      } else {
        colnames(rots) <- c("p_lng", "p_lat")
      }
      # Bind output
      tmp <- do.call(rbind, tmp)
      rots <- cbind.data.frame(tmp, rots)
      return(rots)
    })
    # Bind data
    do.call(rbind, rotations)
  })

  # Match data
  for (i in seq_along(multi_model)) {
    x <- multi_model[[i]]
    mch <- match(x = data$match, table = x$match)
    data[, colnames(x)] <- x[mch, ]
  }

  # Drop match column
  data <- data[, -which(colnames(data) == "match"), drop = TRUE]

  data <- add_palaeorotate_uncertainty(data, model, uncertainty, round)
  warn_missing_palaeocoordinates(data, model)
  data
}

check_palaeorotate_args <- function(
  data,
  lng,
  lat,
  age,
  model,
  uncertainty,
  round,
  call = rlang::caller_env()
) {
  # Errors are reported as coming from the exported function. Without this line,
  # error messages would report `check_palaeorotate_args()`.
  rlang::local_error_call(call)

  check_data_frame(data)

  check_column_presence(data, lng)
  check_column_presence(data, lat)
  check_column_presence(data, age)

  check_class(data, lat, "numeric")
  check_class(data, lng, "numeric")
  check_class(data, age, "numeric")
  check_range(data, lat, -90, 90)
  check_range(data, lng, -180, 180)
  check_range(data, age, 0, Inf)

  rlang::check_number_whole(round, allow_null = TRUE)
  rlang::check_bool(uncertainty)

  # Add stop for removed models
  removed <- c(
    "MULLER2022",
    "MULLER2019",
    "MULLER2016",
    "MATTHEWS2016_mantle_ref",
    "SETON2012"
  )
  m <- removed %in% model
  if (any(m)) {
    cli::cli_abort(
      c(
        "{cli::qty(sum(m))}Selected model{?s} {.val {removed[m]}} {?has/have} recently been removed as {?it is/they are} not in a palaeomagnetic reference frame.",
        "i" = "See {.help [{.fun palaeorotate}](palaeoverse::palaeorotate)} for available models."
      )
    )
  }

  # Model available?
  available <- c(
    "MERDITH2021",
    "MATTHEWS2016_pmag_ref",
    "TorsvikCocks2017",
    "GOLONKA",
    "PALEOMAP"
  )
  model <- rlang::arg_match(model, values = available, multiple = TRUE)
  if (length(model) == 0) {
    cli::cli_abort("{.arg model} must select at least one model.")
  }

  # Set-up ------------------------------------------------------------------
  if (length(model) == 1) {
    new_cols <- c("rot_model", "p_lng", "p_lat")
  } else {
    new_cols <- c(paste0("p_lng_", model), paste0("p_lat_", model))
  }
  # `match` is a temporary column but it still replaces an existing one.
  new_cols <- c(new_cols, if (method == "grid") "rot_age" else "match")
  inform_overwritten_columns(data, new_cols)

  # If only one model selected, add column of model name and set uncertainty
  # to FALSE
  if (length(model) == 1) {
    data$rot_model <- model
    uncertainty <- FALSE
  }
}

# Uncertainty is only computed when more than one model is requested.
add_palaeorotate_uncertainty <- function(data, model, uncertainty, round) {
  if (uncertainty && length(model) > 1) {
    # Calculate uncertainty (range)
    lng_nme <- paste0("p_lng_", model)
    lat_nme <- paste0("p_lat_", model)
    uncertain_lng <- data[, lng_nme, drop = TRUE]
    uncertain_lat <- data[, lat_nme, drop = TRUE]

    # Calculate palaeolatitudinal range
    range_p_lat <- vector("numeric")
    for (i in seq_len(nrow(uncertain_lat))) {
      tmp_lat <- na.omit(as.numeric(uncertain_lat[i, ]))
      if (length(tmp_lat) <= 1) {
        range_p_lat[i] <- NA
        next
      } else {
        range_p_lat[i] <- max(tmp_lat) - min(tmp_lat)
      }
    }

    # Calculate max distance between points
    max_dist <- vector("numeric")
    for (i in seq_len(nrow(uncertain_lat))) {
      # Get combination of coordinates for all models
      tmpdf <- cbind(
        p_lng = as.numeric(uncertain_lng[i, ]),
        p_lat = as.numeric(uncertain_lat[i, ])
      )
      # Exclude NAs
      tmpdf <- na.omit(tmpdf)
      # Allocate NA if only one or less models are available
      if (nrow(tmpdf) <= 1) {
        max_dist[i] <- NA
        next
      } else {
        # Calculate GCD matrix
        dist <- distm(x = tmpdf, fun = distGeo)
        # Convert to km
        dist <- dist / 10^3
        # Get maximum GCD in km
        max_dist[i] <- round(as.numeric(max(dist)), digits = round)
      }
    }
    # Bind data
    data <- cbind.data.frame(data, range_p_lat, max_dist)
  }
  data
}

warn_missing_palaeocoordinates <- function(data, model) {
  if (length(model) > 1) {
    cnames <- c(paste0("p_lng_", model), paste0("p_lat_", model))
  } else {
    cnames <- c("p_lng", "p_lat")
  }
  if (anyNA(data[, cnames])) {
    cli::cli_warn(
      c(
        "Palaeocoordinates could not be reconstructed for all points.",
        "i" = "Either the assigned plate does not exist at the time of reconstruction, or the Global Plate Model(s) do not cover the age of reconstruction."
      )
    )
  }
}
