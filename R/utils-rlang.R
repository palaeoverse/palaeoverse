# Error message formatting rules:
#
# - argument names are wrapped in backticks, e.g. `dis` should be greater than 1
#   This requires using {.arg }.
#
# - column names are wrapped in double quotations marks, e.g. Column "foo" not found in `data`
#   (data is the argument name so is in backticks).
#   This requires using {.val }.
#
# - classes are wrapped in `<>`, e.g. `dis` must be of class <numeric>
#   This requires using {.cls }.

#' Check whether a column exists in the data
#'
#' This errors if `column` doesn't exist in `data`, and it returns no value otherwise.
#'
#' @param data dataframe to check
#' @param column A single column name to check.
#' @param arg The value of `column` to report in the error message if necessary.
#'
#' @noRd
check_column_presence <- function(
  data,
  column,
  arg = rlang::caller_arg(column)
) {
  rlang::check_string(
    column,
    call = rlang::caller_env(),
    arg = arg
  )
  if (!column %in% names(data)) {
    cli::cli_abort(
      "Column {.val {column}} not found in {.arg {rlang::caller_arg(data)}}.",
      call = rlang::caller_env()
    )
  }
}

#' Check whether a column contains missing values
#'
#' This errors if there are missing values.
#'
#' @param data dataframe to check
#' @param column A single column name to check.
#'
#' @noRd
check_na <- function(data, column) {
  values <- data[[column]]
  if (anyNA(values)) {
    cli::cli_abort(
      "Column {.val {column}}  in {.arg {rlang::caller_arg(data)}} must not have missing values.",
      call = rlang::caller_env()
    )
  }
}

#' Check whether a column contains empty strings
#'
#' This errors if there are empty strings (`""`) or strings with whitespaces
#' only.
#'
#' @param data dataframe to check
#' @param column A single column name to check.
#'
#' @noRd
check_empty_string <- function(data, column) {
  values <- data[[column]]
  if (!is.character(values) && !is.factor(values)) {
    return(invisible())
  }
  if (
    any(values == "", na.rm = TRUE) ||
      any(grepl("^\\s+$", values), na.rm = TRUE)
  ) {
    cli::cli_abort(
      "Column {.val {column}} in {.arg {rlang::caller_arg(data)}} must not have empty strings or strings with whitespace(s) only.",
      call = rlang::caller_env()
    )
  }
}

#' Check whether a column is of a particular class
#'
#' This errors if the column doesn't inherit this class.
#'
#' @param data dataframe to check
#' @param column A single column name to check.
#' @param class Name of the class.
#'
#' @noRd
check_class <- function(data, column, class) {
  values <- data[[column]]

  # is.numeric() is TRUE for integers too, but inherits(x, "numeric") is FALSE for
  # integers.
  cond <- if (identical(class, "numeric")) {
    !is.numeric(values)
  } else {
    !inherits(values, class)
  }
  if (cond) {
    # We don't want to use `{obj_type_friendly(values)}` here, to avoid e.g.
    # `Column "max_ma" in `data` must be of class <numeric>, not a character vector.`,
    # which would be less clear.
    cli::cli_abort(
      "Column {.val {column}} in {.arg {rlang::caller_arg(data)}} must be of class {.cls {class}}, not {.cls {class(values)}}.",
      call = rlang::caller_env()
    )
  }
}

#' Check whether all values of a numeric column fall in a custom range
#'
#' This errors if at least one value of `column` is outside the `[min:max]` range.
#'
#' `NA` are considered to be outside of the range.
#'
#' @param data dataframe to check
#' @param column A single column name to check.
#' @param min,max Range limits.
#'
#' @noRd
check_range <- function(data, column, min, max) {
  vals <- data[[column]]
  rng <- vals[vals < min | vals > max]
  if (length(rng) > 0) {
    to_report <- unique(rng)
    truncated <- if (length(to_report) > 5) " (first 5)" else ""
    to_report <- cli::cli_vec(
      head(to_report, n = 5),
      list(`vec-last` = ", ", `vec-sep2` = ", ")
    )

    msg <- if (min == 0 && is.infinite(max)) {
      "All values of column {.val {rlang::caller_arg(column)}} in {.arg {rlang::caller_arg(data)}} must be positive."
    } else {
      "All values of column {.val {rlang::caller_arg(column)}} in {.arg {rlang::caller_arg(data)}} must be between {min} and {max}."
    }

    cli::cli_abort(
      c(
        msg,
        "i" = "Value(s) outside the range{truncated}: {.val {to_report}}."
      ),
      call = rlang::caller_env()
    )
  }
}

#' Check whether an object is a dataframe
#'
#' This errors if `data` isn't a dataframe, and it returns no value otherwise.
#'
#' This duplicates the behaviour of `rlang::check_data_frame()` because we wanted
#' the error message to contain "be of class dataframe".
#'
#' @param data dataframe to check
#' @param allow_empty If `FALSE`, this check errors if `data` has no rows.
#'
#' @noRd
check_data_frame <- function(data, allow_empty = FALSE) {
  if (rlang::is_missing(data) || !is.data.frame(data)) {
    cli::cli_abort(
      "{.arg {rlang::caller_arg(data)}} must be of class {.cls data.frame}, not {obj_type_friendly(data)}.",
      call = rlang::caller_env()
    )
  }
  if (!allow_empty && nrow(data) == 0) {
    cli::cli_abort(
      "{.arg {rlang::caller_arg(data)}} must have at least one row.",
      call = rlang::caller_env()
    )
  }
}


#' Check whether all values of `min_column` are lower than values of `max_column`
#'
#' `NA` values are not considered (e.g. a row where one column is `NA` is not counted).
#'
#' @param data dataframe to check
#' @param min_column Name of column containing min values
#' @param max_column Name of column containing max values
#'
#' @noRd
check_min_lower_than_max <- function(data, min_column, max_column) {
  rows_with_max_smaller_than_min <- which(
    data[, max_column, drop = TRUE] < data[, min_column, drop = TRUE]
  )
  if (length(rows_with_max_smaller_than_min) > 0) {
    truncated <- if (length(rows_with_max_smaller_than_min) > 5) {
      " (first 5)"
    } else {
      ""
    }
    to_report <- cli::cli_vec(
      head(rows_with_max_smaller_than_min, n = 5),
      list(`vec-last` = ", ", `vec-sep2` = ", ")
    )
    cli::cli_abort(
      c(
        "Maximum age must be larger than or equal to minimum age.",
        "i" = "Row(s) of {.arg {rlang::caller_arg(data)}} where {.val {max_column}} is smaller than {.val {min_column}}{truncated}: {.val {to_report}}."
      ),
      call = rlang::caller_env()
    )
  }
}

#' Check whether a call to one of our `plot()` methods contains forbidden arguments
#'
#' These arguments are forbidden because we use them internally in the `plot()` method
#' and changing them would completely change the output.
#'
#' @param ... `plot()` arguments passed by the user that we don't explicitly handle in
#' our `plot()` method.
#' @param forbidden Character vector indicating which `plot` arguments cannot be
#' specified by the user.
#' @param class Name of the class to use in the error message. This is the class that the
#' `plot()` method uses, e.g. if this function is called in `plot.xyz()` then this argument
#' should be `"xyz"`.
#'
#' @noRd
check_forbidden_plot_args <- function(..., forbidden, class) {
  dots <- list(...)
  if (length(dots) > 0) {
    nms <- names(dots)
    forbidden <- nms[nms %in% forbidden]
    if (length(forbidden) > 0) {
      cli::cli_abort(
        c(
          "{cli::qty(forbidden)} Cannot pass argument{?s} {.arg {forbidden}} when calling {.fn plot} on an object of class {.cls {class}}.",
          "i" = "{cli::qty(forbidden)}{?This/These} argument{?s} {?is/are} already set by {.fn plot} internally."
        ),
        call = rlang::caller_env()
      )
    }
  }
}
