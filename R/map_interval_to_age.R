#' Map interval names to numeric ages
#'
#' This function assigns numeric ages to observations based on the names of
#' their earliest and latest intervals, using the boundaries of the intervals
#' of a geological timescale.
#'
#' @param data `data.frame`. A dataframe with `character` columns specifying
#' the earliest and latest interval of each observation.
#' @param early_interval `character`. Name of the column in `data` that
#' contains the earliest interval of the occurrences. Defaults to
#' `"early_interval"`.
#' @param late_interval `character`. Name of the column in `data` that
#' contains the latest interval of the occurrences. Defaults to
#' `"late_interval"`.
#' @param scale `data.frame`. The timescale whose interval boundaries are
#' used, such as [GTS2020] or the output of [time_bins()]. It must contain at
#' least the following named columns: `"interval_name"`, `"max_ma"` and
#' `"min_ma"` (the last two must be `numeric`). Ages must not be negative.
#' Intervals can overlap.
#'
#' @details
#' A missing or empty latest interval is filled with the earliest interval,
#' following the convention of the [Paleobiology Database](https://paleobiodb.org)
#' where the latest interval is only given if it differs from the earliest one.
#' A missing earliest interval gives `NA` ages.
#'
#' Interval names that are not found in `scale` get `NA` ages and a warning
#' is raised.
#'
#' The same interval name can appear several times in `scale` (e.g. "Pridoli"
#' is both a stage and an epoch in [GTS2020]) as long as it always has the
#' same boundaries.
#'
#' @return The input `data` with three appended columns: `interval_max_ma`
#' (maximum age of the earliest interval), `interval_mid_ma` (midpoint between
#' `interval_max_ma` and `interval_min_ma`), and `interval_min_ma` (minimum
#' age of the latest interval).
#'
#' @export
#' @examples
#' data <- data.frame(
#'   name = c("A", "B", "C"),
#'   early_interval = c("Maastrichtian", "Campanian", "Jurassic"),
#'   late_interval = c("Maastrichtian", NA, "Bartonian")
#' )
#' map_interval_to_age(data, scale = GTS2020)
#' map_interval_to_age(data, scale = GTS2012)
map_interval_to_age <- function(
  data,
  early_interval = "early_interval",
  late_interval = "late_interval",
  scale
) {
  ensure_args_are_named(exceptions = "data")

  check_data_frame(data)
  check_column_presence(data, early_interval)
  check_column_presence(data, late_interval)
  check_class(data, early_interval, "character")
  check_class(data, late_interval, "character")

  check_data_frame(scale)
  check_column_presence(scale, "interval_name")
  check_column_presence(scale, "max_ma")
  check_column_presence(scale, "min_ma")
  check_class(scale, "max_ma", "numeric")
  check_class(scale, "min_ma", "numeric")
  check_na(scale, "interval_name")
  check_na(scale, "max_ma")
  check_na(scale, "min_ma")
  check_min_lower_than_max(scale, min_column = "min_ma", max_column = "max_ma")
  # `max_ma` can't be negative either since it is larger than `min_ma`.
  if (any(scale$min_ma < 0)) {
    cli::cli_abort(
      "Column {.val min_ma} in {.arg scale} must not contain negative values."
    )
  }

  # Duplicated names are only ambiguous if their boundaries differ.
  scale <- unique(scale[, c("interval_name", "max_ma", "min_ma")])
  dupes <- unique(scale$interval_name[duplicated(scale$interval_name)])
  if (length(dupes) > 0) {
    truncated <- if (length(dupes) > 3) " (first 3)" else ""
    cli::cli_abort(
      c(
        "Each interval name in {.arg scale} must have a single set of boundaries.",
        "i" = "{cli::qty(length(dupes))}Interval{?s} with several boundaries{truncated}: {.val {head(dupes, n = 3)}}."
      )
    )
  }

  early_vals <- data[[early_interval]]
  late_vals <- data[[late_interval]]
  early_vals[early_vals %in% c("", " ")] <- NA
  late_vals[late_vals %in% c("", " ")] <- NA

  # If we have missing late but not missing early, then use the early interval as late interval too
  late_vals[is.na(late_vals)] <- early_vals[is.na(late_vals)]

  early_idx <- match(early_vals, scale$interval_name)
  late_idx <- match(late_vals, scale$interval_name)

  max_vals <- scale$max_ma[early_idx]
  min_vals <- scale$min_ma[late_idx]
  data$interval_max_ma <- max_vals
  data$interval_mid_ma <- (max_vals + min_vals) / 2
  data$interval_min_ma <- min_vals

  unmatched <- unique(c(
    early_vals[is.na(early_idx) & !is.na(early_vals)],
    late_vals[is.na(late_idx) & !is.na(late_vals)]
  ))
  if (length(unmatched) > 0) {
    truncated <- if (length(unmatched) > 3) " (first 3)" else ""
    cli::cli_warn(
      "{length(unmatched)} interval{?s} of {.arg data} could not be found in {.arg scale}{truncated}: {.val {head(unmatched, n = 3)}}."
    )
  }

  data
}
