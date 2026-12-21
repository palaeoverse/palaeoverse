#' Create a `palaeoverse_data` object to store default argument values
#'
#' @description
#' This function allows you to define default argument values so that they are
#' automatically used in subsequent `palaeoverse` functions.
#'
#' @param data `data.frame`. The occurrence dataframe that will be passed as input
#' to other `palaeoverse` functions.
#' @param lat `character`. The name of the column you wish to be treated
#' as the input latitude (e.g. "lat" or "p_lat"). This column should contain
#' numerical values.
#' @param lng `character`. The name of the column you wish to be treated
#' as the input longitude (e.g. "lng" or "p_lng"). This column should contain
#' numerical values.
#'
#' @details
#' `as_palaeoverse()` records column names to use in other `palaeoverse` functions
#' so that you don't need to pass these names every time. You can find pre-filled
#' templates for common data sources in the "Templates" section below.
#'
#' These column names are stored in the data attributes, available via `attributes()`.
#' Note that some functions (e.g. `merge()` or `dplyr::summarise()`) remove the attributes
#' of their input, so it is best to process the data before calling `as_palaeoverse()` and
#' the other `palaeoverse` functions.
#'
#' All `palaeoverse` functions use this preference order:
#'
#' 1. if a value is explicitly passed in a call, e.g. `bin_lat(lat = "lat", ...)`, then it
#'    is used;
#' 2. if the value is not explicitly passed, e.g. `bin_lat(...)` without specifying `lat` then
#'    the function will first look for the corresponding attribute (in this case, `"lat"`) which
#'    would have been stored by `as_palaeoverse()`:
#'
#'      a. if this attribute is found, it is used;
#'
#'      b. otherwise, the default argument value is used.
#'
#' @section Templates:
#' We provide pre-filled templates for common data providers. You can use these templates in your
#' code but you should ensure that they match your data. Feel free to
#' [open an issue](https://github.com/palaeoverse/palaeoverse/issues) to suggest additional
#' templates, or if you think an existing one needs updating.
#'
#' Note that these templates might change in the future as data providers update them.
#'
#' **Paleobiology Database (PBDB)**
#'
#' ```r
#' as_palaeoverse(data, lat = "lat", lng = "lng")
#' ```
#'
#' **Darwin Core (e.g. GBIF)**
#'
#' ```r
#' as_palaeoverse(data, lat = "decimalLatitude", lng = "decimalLongitude")
#' ```
#'
#' @export
#'
#' @examples
#' # We have a dataframe where the latitude values are stored in "my_lat" column
#' dat <- data.frame(
#'   genus = c("Procolophon", "Araeoscelis", "Broiliellus"),
#'   latitude = c(-32.10, 33.61, 33.80),
#'   longitude = c(26.50, -98.93, -99.20)
#' )
#'
#' # We can store this information as an attribute with as_palaeoverse()
#' dat <- as_palaeoverse(dat, lat = "latitude", lng = "longitude")
#'
#' # Other palaeoverse functions that have a "lat" argument will now automatically use
#' # this information (unless another value is explicitly passed in the call)
#' bins <- lat_bins_degrees(size = 10)
#' bin_lat(data = dat, bins = bins)
as_palaeoverse <- function(data, lat, lng) {
  ensure_args_are_named(exceptions = "data")

  check_data_frame(data, allow_empty = FALSE)

  # Automatically loop through all arguments except for "data".
  args_attributes <- names(match.call())
  args_attributes <- args_attributes[!args_attributes %in% c("", "data")]
  overwritten <- character(0)
  for (arg in args_attributes) {
    value <- get(arg)
    check_column_presence(data, value, arg = arg)
    attr_name <- paste0("palaeoverse_", arg)
    old_value <- attr(data, attr_name)
    if (!is.null(old_value) && !identical(old_value, value)) {
      overwritten <- c(overwritten, arg)
    }
    attr(data, attr_name) <- value
  }
  if (length(overwritten) > 0) {
    cli::cli_inform(
      c(
        "i" = "Overwriting attribute{?s} set in a previous {.fn as_palaeoverse} call: {.arg {overwritten}}."
      )
    )
  }

  # We don't accumulate "palaeoverse_data" classes.
  if (!inherits(data, "palaeoverse_data")) {
    class(data) <- c("palaeoverse_data", class(data))
  }
  data
}

#' @export
print.palaeoverse_data <- function(x, ...) {
  # Large dataframes can have many rows and/or columns and entirely fill the console.
  # We want attributes to be visible to the users so we print them at the end
  NextMethod("print", "x")
  cat("\n")

  att <- names(attributes(x))
  att <- att[startsWith(att, "palaeo")]

  att_list <- vapply(att, function(nm) attr(x, nm), FUN.VALUE = character(1))
  att <- gsub("^palaeoverse\\_", "", att)
  cli::cli_inform(
    "A {.cls data.frame} with {nrow(x)} row{?s} and {ncol(x)} column{?s}."
  )
  if (length(att) > 0) {
    cli::cli_inform(c("i" = "Attributes:"))
    # Indent the bullet points
    d <- cli::cli_div(
      theme = list(ul = list("margin-left" = 2, "padding-left" = 0))
    )
    cli::cli_ul(paste0(att, ": \"", att_list, "\""))
    cli::cli_end(d)
  }
}

#' Determine which value we should use for an argument.
#'
#' In several functions of `palaeoverse`, the value of an argument can come from
#' three different places:
#'
#' - it is explicitly passed to the call, e.g. `bin_lat(..., lat = "my_lat")`
#' - it is not passed to the call but it was set in `as_palaeoverse()`
#' - it is not passed to the call and it was not set in `as_palaeoverse()`
#'
#' `resolve_info()` takes the data and the argument in question, and it returns the
#' appropriate value, following this preference order:
#' 1. `arg` explicitly passed by user
#' 2. value stored in the data attribute
#' 3. `arg` default value in the function definition
#'
#' In the following example, `bin_lat()` would use `lat = "my_lat"` because it is
#' explicitly passed:
#'
#' ```
#' dat <- as_palaeoverse(dat, lat = "some_lat")
#' bin_lat(dat, ..., lat = "my_lat")
#' ```
#'
#' In the following example, `bin_lat()` would use `lat = "some_lat"`:
#'
#' ```
#' dat <- as_palaeoverse(dat, lat = "some_lat")
#' bin_lat(dat, ...)
#' ```
#'
#' In the following example, `bin_lat()` would use `lat = "lat"` (the default
#' value of this argument):
#'
#' ```
#' bin_lat(dat, ...)
#' ```
#'
#' @noRd
resolve_info <- function(data, arg) {
  arg_name <- rlang::caller_arg(arg)
  arg_val <- arg

  arg_present_in_call <- arg_name %in%
    names(rlang::call_args(rlang::caller_call()))
  value_from_attr <- attr(data, paste0("palaeoverse_", arg_name))

  if (isTRUE(arg_present_in_call)) {
    if (!is.null(value_from_attr)) {
      cli::cli_inform(
        c(
          "i" = 'Using {.code {arg_name} = "{arg_val}"} instead of {.code {arg_name} = "{value_from_attr}"} set in {.fn as_palaeoverse}.'
        )
      )
    }
    return(arg_val)
  } else {
    if (!is.null(value_from_attr)) {
      return(value_from_attr)
    } else {
      return(arg_val)
    }
  }
}
