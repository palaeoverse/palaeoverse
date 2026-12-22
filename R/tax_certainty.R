#' Classify the certainty of taxonomic identifications
#'
#' Check whether a given taxonomic name is certain or uncertain by screening
#' for common substitutes, abbreviations, qualifiers, and notations for
#' denoting the certainty of taxonomic identifications (see Details for
#' screening values).
#'
#' @param data \code{data.frame}. A \code{data.frame} with a named column
#'   containing the taxonomic names to be checked.
#' @param name \code{character}. The column name of the taxonomic names you
#'   wish to check (e.g. "identified_name").
#' @param terms \code{list}. A named list of uncertainty terms to screen
#'   `name` for. Matched values will be classified as "uncertain". A
#'   pre-defined named list of terms is screened for by default (see Details).
#'   These terms can be ignored (e.g. `terms = list(species = NULL)`), or
#'   replaced through this argument (e.g. `terms = list(species = "sp1")`).
#'   Note, screened terms are not case-sensitive.
#' @param certainty \code{vector}. A vector of length two denoting
#'   how certainty should be coded. The first element of the vector denotes
#'   "certain" status (default: 1), while the second denotes "uncertain"
#'   status (default: 0).
#' @param append \code{logical}. If \code{TRUE} (default), the returned object
#'   is a \code{data.frame} consisting of the input \code{data} with a column
#'   denoting the taxonomic "certainty" appended. If \code{FALSE}, a two-column
#'   \code{data.frame} containing the input `name` and the taxonomic
#'   identification certainty status is returned.
#'
#' @return When `append` is \code{TRUE}, the input \code{data} with an
#'   appended "certainty" column classifying each taxon (default). When
#'   \code{append} is `FALSE`, a two-column \code{data.frame} with input `name`
#'   and 'certainty' column classifying each taxon.
#'
#' @details This function screens `name` for common substitutes,
#'   abbreviations, qualifiers, and notations expressing uncertainty in
#'   taxonomic identifications. When **any** of these notations are present,
#'   the taxonomic name is considered uncertain, while in their absence, the
#'   taxonomic name is considered certain. A pre-defined named list of terms
#'   is screened for by default (i.e.
#'   `list(subspecies = c("(?<!n\\. )ssp\\.", "(?<!n\\. )subsp\\."), ...)`),
#'   with the following names and values:
#'
#'   - subspecies: ssp., subsp. (while ignoring n. ssp. and n. subsp.)
#'   - species: sp., spp. (while ignoring n. sp. and n. spp.)
#'   - genus: gen. (while ignoring n. gen. and n. gen.)
#'   - family: fam. (while ignoring n. fam.)
#'   - indeterminable: indeterminabilis, indeterminata, indet., ind.
#'   - uncertain: incerta, ind., ?, "", ''
#'   - confer: confer, cf., cfr., conf.
#'   - dubia: dubia, sp. dub., nomen dubium
#'   - incertae: incertae sedis, inc. sed.
#'   - problematica: problematica
#'   - informal: informal
#'   - unavailable: NA
#'   - trace: ex., exuvia, exuviae
#'   - not_specified: NO_X_SPECIFIED, where X is any character string
#'
#'   Additional terms to screen for can be provided via the `terms` argument
#'   via a named list (e.g. `terms = list(custom = "species1")`). In addition,
#'   the pre-defined named list can be modified to omit, or update certain
#'   terms (e.g. `terms = list(species = NULL)` or
#'   `terms = list(genus = c("(?<!n\\. )gen\\.")`). Note, while this function
#'   intends to minimise false positives (e.g. use of "sp." over "sp" to avoid
#'   mid-name matches, ignoring "n. gen." (new genus) but flagging "gen."),
#'   it is the responsibility of the user to understand the scale of risk for
#'   screened terms with respect to the input data.
#'
#'   The pre-defined list is intended to be comprehensive, and is informed by:
#'
#'   - Sigovini, M., Keppel, E., & Tagliapietra, D. (2016). Open Nomenclature in
#'   the biodiversity era. *Methods in Ecology and Evolution*, 7(10), 1217-1225.
#'   \doi{10.1111/2041-210X.12594}.
#'
#'   If you wish additional terms to be screened for by default, please
#'   raise a [GitHub Issue](https://github.com/palaeoverse/palaeoverse/issues).
#'
#' @section Developer(s):
#'     Lewis A. Jones, Bruna M. Farina
#' @section Reviewer(s):
#'     Lewis A. Jones, Bethany J. Allen, & William Gearty
#'
#' @examples
#' # Get internal data
#' data(tetrapods)
#' data <- tetrapods[1:100, ]
#' # Summarise taxonomic certainty
#' certainty <- tax_certainty(data = data, name = "identified_name",
#'                            append = FALSE)
#' # Append uncertainty to dataframe
#' certainty <- tax_certainty(data = data, name = "identified_name",
#'                            certainty = c("certain", "uncertain"),
#'                            append = TRUE)
#' # Turn off subspecies- and species-level screening terms (genus-level data)
#' certainty <- tax_certainty(data = data, name = "identified_name",
#'                            terms = list(subspecies = NULL, species = NULL),
#'                            certainty = c("certain", "uncertain"),
#'                            append = FALSE)
#' @export
tax_certainty <- function(
  data,
  name,
  terms = NULL,
  certainty = c(1, 0),
  append = TRUE
) {
  ensure_args_are_named(exceptions = "data")
  check_data_frame(data)
  check_column_presence(data, name)
  check_class(data, name, "character")

  if (!is.null(terms) && !is.list(terms)) {
    cli::cli_abort(
      "{.arg terms} must be of class {.cls list} or {.code NULL}, not {obj_type_friendly(terms)}."
    )
  }
  rlang::check_bool(append)

  # If `append = FALSE`, existing columns are dropped rather than overwritten.
  if (append) {
    inform_overwritten_columns(data, "certainty")
  }

  # Create temporary data column to not replace original values
  data$certainty <- data[[name]]
  # Replace empty rows with NA
  data$certainty <- gsub(
    pattern = "^$|^\\s+$",
    replacement = NA_character_,
    x = data$certainty
  )
  # Terms to screen for
  screen <- list(
    subspecies = c("(?<!n\\. )ssp\\.", "(?<!n\\. )subsp\\."),
    species = c("(?<!n\\. )sp\\.", "(?<!n\\. )spp\\."),
    genus = c("(?<!n\\. )gen\\."),
    family = c("(?<!n\\. )fam\\."),
    indeterminable = c(
      "indeterminabilis",
      "indeterminata",
      "indet\\.",
      "ind\\."
    ),
    uncertain = c("incerta", "\\?", "\\\"\\\"", "\\\'\\\'"),
    confer = c("confer$", "cf\\.", "cfr\\.", "conf\\."),
    dubia = c("dubia$", "sp\\. dub\\.", "nomen dubium"),
    incertae = c("incertae sedis", "inc\\. sed\\."),
    problematica = c("problematica"),
    informal = c("informal"),
    unavailable = c("^NA$"),
    trace = c("ex\\.", "exuvia", "exuviae"),
    not_specified = c("NO_.*_SPECIFIED")
  )
  # Update pre-defined terms and/or include custom terms
  screen[names(terms)] <- terms
  # Drop NULL screening terms if present
  screen <- screen[!unlist(lapply(screen, is.null))]
  # Identify taxonomic certainty
  patterns <- unlist(screen, use.names = FALSE)
  matches <- lapply(
    patterns,
    grepl,
    x = data$certainty,
    ignore.case = TRUE,
    perl = TRUE
  )
  matches <- do.call(cbind, matches)
  # Explicitly test NA
  matches <- cbind(matches, is.na = is.na(data$certainty))
  # Calculate row sums (1 (or more) = match/uncertain, 0 = no match/certain)
  matches <- rowSums(matches)
  # Match user definitions
  # first element of `certainty` is certain (0 + 1), second uncertain (>1 + 1)
  matches <- matches + 1
  # Update values with more than 1 uncertainty match
  matches[matches >= 2] <- 2
  # Extract certainty
  classif <- certainty[matches]
  # Add certainty
  data$certainty <- classif
  # Extract only names and certainty
  if (!append) {
    data <- data[, c(name, "certainty")]
  }
  return(data)
}
