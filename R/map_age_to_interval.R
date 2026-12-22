#' Map numeric ages to interval names
#'
#' This function assigns observations to intervals of a geological timescale
#' based on their maximum and minimum ages.
#'
#' @param data `data.frame`. A dataframe with `numeric` columns specifying
#' the maximum and minimum age of each observation. Ages can be missing but
#' not negative.
#' @param max_ma `character`. Name of the column in `data` that contains
#' the maximum age of the observations. Defaults to `"max_ma"`.
#' @param min_ma `character`. Name of the column in `data` that contains
#' the minimum age of the observations. Defaults to `"min_ma"`.
#' @param timescale `data.frame`. The timescale to which ages are assigned,
#' such as the output of [time_bins()]. It must contain at least the
#' following named columns: `"interval_name"`, `"max_ma"` and `"min_ma"`
#' (these columns must be `numeric`). Intervals must not overlap and ages
#' must not be negative.
#'
#' @details
#' Ages that fall outside of `timescale` (or in a gap between its intervals) are assigned
#' `NA` and a warning is raised.
#'
#' An age falling on the boundary between two intervals is assigned depending
#' on whether it is a minimum age or a maximum age. A maximum age on a boundary
#' belongs to the younger interval, and a minimum age on a boundary belongs to
#' the older interval.
#'
#' @return The input `data` with two appended columns: `early_interval`
#' (interval of `timescale` containing the maximum age) and
#' `late_interval` (interval of `timescale` containing the minimum age).
#'
#' @export
#' @examples
#' data <- data.frame(
#'   name = c("A", "B", "C"),
#'   max_ma = c(70, 80, 190),
#'   min_ma = c(66, 75, 40)
#' )
#' map_age_to_interval(data, timescale = time_bins(rank = "stage"))
#' map_age_to_interval(data, timescale = time_bins(rank = "period"))
#'
#' # Use a custom timescale
#' my_timescale <- data.frame(
#'   interval_name = c("Early", "Middle", "Late"),
#'   max_ma = c(200, 100, 72),
#'   min_ma = c(100, 72, 0)
#' )
#' map_age_to_interval(data, timescale = my_timescale)
map_age_to_interval <- function(
  data,
  max_ma = "max_ma",
  min_ma = "min_ma",
  timescale
) {
  ensure_args_are_named(exceptions = "data")

  check_data_frame(data)
  check_column_presence(data, max_ma)
  check_column_presence(data, min_ma)
  check_class(data, max_ma, "numeric")
  check_class(data, min_ma, "numeric")
  check_min_lower_than_max(data, min_column = min_ma, max_column = max_ma)
  # Not check_range(): missing ages are allowed here.
  for (col in c(max_ma, min_ma)) {
    if (any(data[[col]] < 0, na.rm = TRUE)) {
      cli::cli_abort(
        "Column {.val {col}} in {.arg data} must not contain negative values."
      )
    }
  }

  check_data_frame(timescale)
  check_column_presence(timescale, "interval_name")
  check_column_presence(timescale, "max_ma")
  check_column_presence(timescale, "min_ma")
  check_class(timescale, "max_ma", "numeric")
  check_class(timescale, "min_ma", "numeric")
  check_na(timescale, "max_ma")
  check_na(timescale, "min_ma")
  check_min_lower_than_max(
    timescale,
    min_column = "min_ma",
    max_column = "max_ma"
  )
  # `max_ma` can't be negative either since it is larger than `min_ma`.
  if (any(timescale$min_ma < 0)) {
    cli::cli_abort(
      "Column {.val min_ma} in {.arg scale} must not contain negative values."
    )
  }

  # Check whether the intervals overlap: sort by the lower bound and check whether the upper
  # bound in row i is larger than the lower bound in row i+1.
  #
  # Examples:
  #    L   U
  #    1   2
  #    3   4
  #    5   6
  # -> no overlap because all(c(2, 4) <= c(3, 5)) is true
  #
  #    L   U
  #    1   2
  #    1   4
  #    5   6
  # -> overlap because all(c(2, 4) <= c(1, 5)) is false
  timescale <- timescale[order(timescale$min_ma), ]
  overlap <- which(head(timescale$max_ma, -1) > timescale$min_ma[-1])
  if (length(overlap) > 0) {
    truncated <- if (length(overlap) > 3) " (first 3)" else ""
    overlap <- head(overlap, n = 3)
    # cli has no indented bullet type, so add the bullet to indented lines.
    pairs <- paste0(
      "{cli::symbol$bullet} {.val ",
      timescale$interval_name[overlap],
      "} and {.val ",
      timescale$interval_name[overlap + 1],
      "}"
    )
    cli::cli_abort(
      c(
        "Intervals in {.arg scale} must not overlap.",
        "i" = "Overlapping intervals{truncated}:",
        rlang::set_names(pairs, " ")
      )
    )
  }

  max_vals <- data[[max_ma]]
  min_vals <- data[[min_ma]]

  # How to find which interval an age falls into?
  #
  # Here, the min and max ages in our data can be processed separately because
  # each value can fall in a different interval, or be NA, independently from the other. So the
  # examples below consider a given value `x`.
  #
  # For a given `x`: find the interval whose lower bound is closest but still lower
  # than `x`. Then determine whether the upper bound of this interval is greater
  # than `x`. This allows us to find cases where `x` falls in a gap:
  #
  #       int. A            int. B      int. C
  #  |==============|     |========|==============|
  # 750            500   400      250             1
  #
  # If `x` is 430, then the largest-but-smaller lower bound is 250, making interval B a candidate.
  # However, the upper bound of B is 400, which is smaller than `x`. Therefore, the interval for
  # `x` is NA.
  #
  #
  # Note: a maximum age on a boundary belongs to the younger interval, and a minimum age on a
  # boundary belongs to the older interval:
  #
  #       int. A        int. B
  #  |==============|==============|
  # 500            250             1
  #
  # A maximum age equal to 250 belongs to (younger) interval B.
  # A minimum age equal to 250 belongs to (older) interval A.

  # Find the index of the early interval
  early_idx <- findInterval(max_vals, timescale$min_ma, left.open = TRUE)
  early_idx[max_vals %in% timescale$min_ma[1]] <- 1 # The youngest boundary has no younger interval to fall back on.
  early_idx[
    early_idx == 0 | max_vals > timescale$max_ma[pmax(early_idx, 1)]
  ] <- NA

  # Find the index of the late interval
  late_idx <- findInterval(min_vals, timescale$min_ma)
  late_idx[
    late_idx == 0 | min_vals >= timescale$max_ma[pmax(late_idx, 1)]
  ] <- NA

  # Store the corresponding interval names in the output data
  data$early_interval <- timescale$interval_name[early_idx]
  data$late_interval <- timescale$interval_name[late_idx]

  n_unmatched <- sum(
    (is.na(early_idx) & !is.na(max_vals)) | (is.na(late_idx) & !is.na(min_vals))
  )
  if (n_unmatched > 0) {
    cli::cli_warn(
      "{n_unmatched} row{?s} of {.arg data} {?has/have} ages that could not be mapped to an interval of {.arg timescale}."
    )
  }

  data
}
