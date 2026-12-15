#' Taxonomic spell check
#'
#' A function to check for and count potential spelling variations of the same
#' taxon. To check them within higher taxonomic groups (e.g. "family"), use
#' [group_apply()] (see examples).
#'
#' @param data \code{data.frame}. A dataframe with a named column containing
#' taxon names (e.g. "species", "genus"). NA values or empty strings in this
#' column (i.e. "" and " ") are ignored.
#' @param name \code{character}. The column name of the taxon names you wish
#' to check (e.g. "genus").
#' @param dis \code{numeric}. The dissimilarity threshold: a value greater than
#' 0 (completely dissimilar), and less than 1 (completely similar).
#' Potential synonyms above this threshold are not returned.
#' This value is set to 0.05 by default, but the user might wish to experiment
#' with this value for their specific data.
#' @param start \code{numeric}. The number of shared characters at the
#' beginning of potential synonyms that should match. Potential synonyms below
#' this value will not be returned. By default this value is set to 1 (i.e.
#' the first letter of synonyms must match).
#'
#' @return A `data.frame` with each row reporting a pair of potential synonyms
#' (this `data.frame` can have zero rows) with the following columns:
#'
#' - `"greater"` contains the most common synonym in each pair.
#' - `"lesser"` contains the least common synonym in each pair.
#' - `"count_greater"` and `"count_lesser"` contain the respective counts of each
#'   synonym in a pair.
#'
#' This `data.frame` may also have the attribute `non_letter_name`, a vector of
#' taxon names which contain non-letter characters, if any were detected.
#'
#' @details The function also performs a check for non-letter characters which
#' are not expected to be present in correctly-formatted taxon names. Names that
#' contain non-letter characters can be found with
#' `attr(<output>, "non_letter_name")`.
#'
#' Comparisons are performed using the Jaro dissimilarity metric via
#' \code{\link[stringdist:stringdistmatrix]{stringdist::stringdistmatrix()}}.
#'
#' As all string distance metrics rely on approximate string matching,
#' different metrics can produce different results. This function uses Jaro
#' distance as it was designed with short, typed strings in mind, but good
#' practice should include comparisons using multiple metrics, and ultimately
#' specific taxonomic vetting where possible. A more complete implementation
#' and workflow for cleaning taxonomic occurrence data is available in the
#' `fossilbrush` R package on CRAN.
#'
#' @section Reference:
#' van der Loo, M. P. J. (2014). The stringdist package for approximate string
#' matching. The R Journal 6, 111-122.
#'
#' @section Developer(s):
#' Joseph T. Flannery-Sutherland & Lewis A. Jones
#' @section Reviewer(s):
#' Lewis A. Jones, Kilian Eichenseer & Christopher D. Dean
#' @importFrom stats na.omit
#' @importFrom stringdist stringdistmatrix
#' @examples
#' \dontrun{
#' # load occurrence data
#' data("tetrapods")
#' # Check all taxon names
#' ex1 <- tax_check(data = tetrapods, name = "genus", dis = 0.1)
#' # Check taxon names by family
#' ex2 <- group_apply(tetrapods, group = "family", fun = tax_check,
#'                    name = "genus", dis = 0.1)
#' }
#' @export
tax_check <- function(
  data,
  name = "genus",
  dis = 0.05,
  start = 1
) {
  ensure_args_are_named(exceptions = "data")

  # ARGUMENT CHECKS --------------------------------------------------------- #

  check_data_frame(data)
  check_column_presence(data, name)

  # Replace missing values with NA
  data[grep("^$|^\\s+$", data[, name, drop = TRUE]), name] <- NA

  check_class(data, name, "character")

  # dis: a 1L numeric > 0 and < 1
  rlang::check_number_decimal(dis)
  if (dis <= 0 || dis >= 1) {
    cli::cli_abort("{.arg dis} must be greater than 0 and less than 1.")
  }

  rlang::check_number_whole(start, min = 0)

  # check for non-letter characters
  nm <- sort(unique(
    grep("[^[:alpha:] ]", data[, name, drop = TRUE], value = TRUE)
  ))

  # FORMAT INPUT DATA ------------------------------------------------------- #

  # drop missing names
  all_names <- data[, name, drop = TRUE]
  ob <- unique(all_names[!is.na(all_names)])

  # RUN COMPARISONS --------------------------------------------------------- #

  # if there is are not multiple names, skip
  if (length(ob) < 2) {
    flag <- NULL

    # otherwise perform comparisons
  } else {
    # else get the Jaro distance matrix for the names
    test <- stringdist::stringdistmatrix(a = ob, b = ob, method = "jw")
    colnames(test) <- rownames(test) <- ob

    # set self matches to max dissimilarity for removal in the next step
    diag(test) <- 1

    # subset to those which fall below the dissimilarity threshold
    flag <- which(test < dis, arr.ind = TRUE)

    # if there are no remaining flagged names, return NULL
    if (length(flag) == 0) {
      flag <- NULL

      # otherwise additionally filter using shared starting/ending letters
    } else {
      # retrieve names
      flag <- cbind(ob[flag[, 1]], ob[flag[, 2]])
      # drop equivalent rows (xy, yx pairs)
      eq <- duplicated(t(apply(flag, 1, function(z) {
        paste0(sort(z))
      })))
      flag <- flag[!eq, , drop = FALSE]

      # cull by first y letter non-matches
      if (!is.null(start)) {
        c1 <- substr(flag[, 1], start = 1, stop = start)
        c2 <- substr(flag[, 2], start = 1, stop = start)
        flag <- flag[which(c1 == c2), , drop = FALSE]
      }

      # if there are no remaining flagged names, return NULL
      if (length(flag) == 0) {
        flag <- NULL
      }
    }
  }

  # FORMAT OUTPUT ----------------------------------------------------------- #

  out <- as.data.frame(flag)
  tab_name <- table(all_names)
  out$f1 <- as.vector(tab_name[match(out$V1, names(tab_name))])
  out$f2 <- as.vector(tab_name[match(out$V2, names(tab_name))])

  if (nrow(out) == 0) {
    out <- data.frame(
      greater = character(0),
      lesser = character(0),
      count_greater = integer(0),
      count_lesser = integer(0)
    )
  } else {
    # reorder rows so the more frequent synonym is in the first column
    mins <- apply(out[, 3:4], 1, which.min) - 1
    maxs <- abs(mins - 1)
    fq1 <- unlist(out[, 3:4])[seq_along(maxs) + (maxs * length(maxs))]
    fq2 <- unlist(out[, 3:4])[seq_along(mins) + (mins * length(mins))]
    mins <- unlist(out[, 1:2])[seq_along(mins) + (mins * length(mins))]
    maxs <- unlist(out[, 1:2])[seq_along(maxs) + (maxs * length(maxs))]
    out <- data.frame(
      greater = as.vector(maxs),
      lesser = as.vector(mins),
      count_greater = fq1,
      count_lesser = fq2
    )
    out <- out[order(out$greater, out$lesser, method = "radix"), ]
    row.names(out) <- NULL
  }

  if (length(nm) > 0) {
    cli::cli_warn(
      c(
        "Some names had non-letter characters.",
        "i" = "See which ones with {.code attr(<output>, \"non_letter_name\")}."
      )
    )
    attr(out, "non_letter_name") <- nm
  }

  out
}
