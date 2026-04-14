#' Extract Variable Labels from SDTM Metadata
#'
#' Given a metadata data frame containing SDTM domain specifications,
#' this function returns a named vector mapping variable names to their labels.
#'
#' @param meta A data frame with at least the columns `variable` and `label`.
#'   Typically imported from an SDTM metadata file (e.g., Excel, CSV).
#' @param domain Optional character string specifying a single domain (e.g., "DM").
#'   If provided, only variables from that domain are returned.
#'
#' @return A named character vector where names are variable names and values are
#'   the corresponding labels. If `domain` is specified and not found, returns
#'   an empty vector with a warning.
#'
#' @examples
#' # Example metadata (like the one shown)
#' sdtm_meta <- data.frame(
#'   domain = c("DM", "DM", "DM"),
#'   variable = c("STUDYID", "USUBJID", "AGE"),
#'   label = c("Study Identifier", "Unique Subject Identifier", "Age"),
#'   type = c("Char", "Char", "Num"),
#'   core = c("Req", "Req", "Exp"),
#'   min_ig_version = c("3.3", "3.3", "3.3"),
#'   stringsAsFactors = FALSE
#' )
#'
#' # Extract all labels
#' all_labels <- extract_labels(sdtm_meta)
#' print(all_labels)
#'
#' # Extract only DM labels
#' dm_labels <- extract_labels(sdtm_meta, domain = "DM")
#' print(dm_labels)
#'
#' @export
extract_labels <- function(meta, domain = NULL) {
  # Input validation
  if (!is.data.frame(meta)) {
    stop("'meta' must be a data frame.")
  }
  required_cols <- c("variable", "label")
  missing_cols <- setdiff(required_cols, colnames(meta))
  if (length(missing_cols) > 0) {
    stop("Metadata must contain columns: ", paste(required_cols, collapse = ", "))
  }

  # Subset by domain if provided
  if (!is.null(domain)) {
    if (!"domain" %in% colnames(meta)) {
      stop("Metadata lacks 'domain' column; cannot filter by domain.")
    }
    meta <- meta[meta$domain == domain, ]
    if (nrow(meta) == 0) {
      warning("Domain '", domain, "' not found in metadata. Returning empty vector.")
      return(c())
    }
  }

  # Create named vector
  labels <- stats::setNames(meta$label, meta$variable)

  # Ensure uniqueness (if duplicate variable names exist, keep last occurrence)
  if (any(duplicated(names(labels)))) {
    warning("Duplicate variable names found. Keeping last occurrence per name.")
    labels <- labels[!duplicated(names(labels), fromLast = TRUE)]
  }

  return(labels)
}
