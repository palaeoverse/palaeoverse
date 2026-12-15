#' Generate pseudo-occurrences from temporal range data
#'
#' A function to generate interval-level pseudo-occurrences for taxa based on
#' temporal ranges (e.g. the output of \code{\link{tax_range_time}}). While the
#' resulting pseudo-occurrences should not be treated as equivalent to actual
#' occurrence data (e.g. like that from the Paleobiology Database), such
#' pseudo-occurrences may be useful for performing statistical analyses where
#' the row representing a taxon must be replicated for each interval through
#' which the taxon persisted.
#'
#' @param data \code{dataframe}. A dataframe of taxa (such as that
#'   produced by \code{\link{tax_range_time}}) with columns for the maximum and
#'   minimum ages (FADs and LADs). Each row should represent a unique taxon.
#'   Additional columns may be included (e.g. taxon names, additional taxonomy,
#'   etc) and will be included in the returned \code{data.frame}. If required,
#'   `numeric` ages can be generated from interval names via the
#'   \code{\link{look_up}} function.
#' @param max_ma \code{character}. The name of the column you wish to be treated
#'   as the maximum limit (FADs) of the age range (e.g. "max_ma").
#' @param min_ma \code{character}. The name of the column you wish to be treated
#'   as the minimum limit (LADs) of the age range (e.g. "min_ma").
#' @param bins \code{dataframe}. A dataframe of the bins that you wish to
#'   allocate pseudo-occurrences to such as that returned by
#'   \code{\link[palaeoverse:time_bins]{time_bins()}}. This dataframe must
#'   contain at least the following named columns: "bin", "max_ma" and
#'   "min_ma". Columns "max_ma" and "min_ma" must be `numeric` values.
#' @param scale \code{character}. Specify the desired geological timescale to be
#'   used, either "GTS2020" or "GTS2012". Passed to
#'   \code{\link[palaeoverse:time_bins]{time_bins()}} if \code{bins} is not
#'   specified.
#' @param rank \code{character}. Specify the desired stratigraphic rank. Choose
#'   from: "stage", "epoch", "period", "era", and "eon". Passed to
#'   \code{\link[palaeoverse:time_bins]{time_bins()}} if \code{bins} is not
#'   specified.
#' @param ext_orig \code{logical}. Should two additional columns be added to
#'   identify the intervals in which taxa originated and went extinct?
#'
#' @return A \code{dataframe} where each row represents an interval during which
#'   a taxon in the original user-supplied data persisted. The columns are
#'   identical to those in the user-supplied data with additional columns
#'   included to identify the intervals. If \code{ext_orig} is \code{TRUE},
#'   two additional columns are added to identify in which intervals taxa
#'   originated and went extinct.
#' @section Developer(s):
#'   William Gearty & Lewis A. Jones
#' @section Reviewer(s):
#'   Lewis A. Jones
#' @export
#' @examples
#' data <- data.frame(name = c("A", "B", "C"),
#'                     max_ma = c(150, 60, 30),
#'                     min_ma = c(110, 20, 0))
#' ex <- tax_expand_time(data)
#'
#' bins <- time_bins(scale = "GTS2012", rank = "stage")
#' ex2 <- tax_expand_time(data, bins = bins)
tax_expand_time <- function(
  data,
  max_ma = "max_ma",
  min_ma = "min_ma",
  bins = NULL,
  scale = "GTS2020",
  rank = "stage",
  ext_orig = TRUE
) {
  ensure_args_are_named(exceptions = "data")
  check_data_frame(data)

  was_tibble <- inherits(data, "tbl_df")
  data <- remove_tibble_class(data)

  check_column_presence(data, max_ma)
  check_column_presence(data, min_ma)

  check_class(data, min_ma, "numeric")
  check_class(data, max_ma, "numeric")
  check_range(data, min_ma, 0, Inf)
  check_range(data, max_ma, 0, Inf)

  rlang::check_bool(ext_orig)

  if (is.null(bins)) {
    rlang::check_string(scale)
    rlang::check_string(rank)
    rank <- rlang::arg_match(
      rank,
      values = c("stage", "epoch", "period", "era", "eon")
    )
    bins <- time_bins(rank = rank, scale = scale)
  } else {
    check_data_frame(bins)

    bins <- remove_tibble_class(bins)

    check_column_presence(bins, "bin")
    check_column_presence(bins, "max_ma")
    check_column_presence(bins, "min_ma")
  }

  check_min_lower_than_max(data, min_ma, max_ma)

  if (anyDuplicated(data) > 0) {
    cli::cli_abort("{.arg data} must not have duplicated rows.")
  }

  # add a taxon index column (since we can't guarantee there's a "name" column)
  # use a very unique column name so we don't clobber any existing columns
  data$this_is_a_unique_index_column_name <- seq_len(nrow(data))

  # replicate taxon rows for each interval they span
  dat_list <- lapply(seq_len(nrow(bins)), function(i) {
    int_tax <- data[
      data[, min_ma, drop = TRUE] < bins$max_ma[i] &
        data[, max_ma, drop = TRUE] > bins$min_ma[i],
    ]
    if (ext_orig) {
      int_tax$ext <- int_tax[, min_ma, drop = TRUE] >= bins$min_ma[i] &
        int_tax[, min_ma, drop = TRUE] > 0
      int_tax$orig <- int_tax[, max_ma, drop = TRUE] <= bins$max_ma[i]
    }
    if (nrow(int_tax) == 0) {
      return(NULL)
    }
    suppressWarnings(cbind(int_tax, bins[i, ]))
  })
  dat <- do.call(rbind, dat_list)
  rownames(dat) <- NULL
  dat <- dat[order(dat$this_is_a_unique_index_column_name), ]
  # remove the index column
  dat$this_is_a_unique_index_column_name <- NULL
  restore_tibble_class(dat, was_tibble)
}
