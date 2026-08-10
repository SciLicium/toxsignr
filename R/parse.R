#' JSON to tibble, with stable columns and types
#'
#' Two rules run through everything here: an empty result still has the right
#' columns and types, so downstream code need not branch on emptiness; and
#' integer columns stay integer rather than becoming doubles.
#'
#' @keywords internal
#' @name toxsignr-parse
NULL

TSX_SIGNATURE_COLUMNS <- c(
  "tsx_id", "name", "signature_type", "exp_type", "species_name", "tissue_name",
  "disease_name", "cell_name", "cell_line_name", "chemical_names",
  "up_entity_number", "down_entity_number", "interrogated_entity_number",
  "has_expression", "pvalue", "cutoff", "identifier_type", "created_at",
  "id", "factor_id", "project_tsx_id", "project_id"
)

TSX_COMPARE_COLUMNS <- c(
  "tsx_id", "name", "signature_type", "species_name", "tissue_name",
  "disease_name", "chemical_names", "chemical", "up_up", "down_down",
  "concordant", "discordant", "jaccard", "score", "pvalue",
  "up_entity_number", "down_entity_number", "signature_id", "project_id"
)

TSX_PROJECT_COLUMNS <- c(
  "tsx_id", "name", "description", "status", "project_type", "pubmed_id",
  "cross_link", "assay_count", "signature_count", "created_at", "id", "owner_id"
)

TSX_ASSAY_COLUMNS <- c(
  "tsx_id", "name", "description", "exp_type", "species_name", "tissue_name",
  "cell_name", "cell_line_name", "dev_stage", "generation", "sex_type",
  "created_at", "id", "project_id"
)

TSX_INT_COLUMNS <- c(
  "up_entity_number", "down_entity_number", "interrogated_entity_number",
  "up_up", "down_down", "concordant", "discordant", "count", "total",
  "entrez_id", "aop_id", "ke_id", "assay_count", "signature_count", "n_support"
)

TSX_DBL_COLUMNS <- c(
  "jaccard", "score", "pvalue", "cutoff", "log2fc", "padj", "confidence", "x", "y"
)

# List-valued fields stay list-columns; flattening them would lose information.
TSX_LIST_COLUMNS <- c("chemical_names", "synonyms", "key_events")

#' @keywords internal
as_tsx_tibble <- function(records, columns = NULL) {
  records <- records %||% list()

  if (!length(records)) {
    if (is.null(columns)) {
      return(tibble::tibble())
    }
    empty <- lapply(columns, function(nm) empty_column(nm))
    names(empty) <- columns
    return(tibble::as_tibble(empty))
  }

  present <- unique(unlist(lapply(records, names)))
  ordered <- if (is.null(columns)) present else c(columns, setdiff(present, columns))

  cols <- lapply(ordered, function(nm) extract_column(records, nm))
  names(cols) <- ordered
  tibble::as_tibble(cols)
}

extract_column <- function(records, name) {
  values <- lapply(records, function(rec) rec[[name]])

  if (name %in% TSX_LIST_COLUMNS) {
    return(lapply(values, function(v) if (is.null(v)) character(0) else unlist(v, use.names = FALSE)))
  }

  flat <- vapply(values, function(v) {
    if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]])
  }, character(1))

  if (name %in% TSX_INT_COLUMNS) {
    return(suppressWarnings(as.integer(flat)))
  }
  if (name %in% TSX_DBL_COLUMNS) {
    return(suppressWarnings(as.numeric(flat)))
  }
  if (grepl("^(has_|is_)", name)) {
    return(as.logical(flat))
  }
  flat
}

empty_column <- function(name) {
  if (name %in% TSX_LIST_COLUMNS) {
    return(list())
  }
  if (name %in% TSX_INT_COLUMNS) {
    return(integer(0))
  }
  if (name %in% TSX_DBL_COLUMNS) {
    return(numeric(0))
  }
  if (grepl("^(has_|is_)", name)) {
    return(logical(0))
  }
  character(0)
}

#' @keywords internal
facets_to_tibbles <- function(payload) {
  out <- list()
  for (key in names(payload)) {
    cols <- if (identical(key, "exp_types")) c("value", "count") else c("id", "name", "count")
    out[[key]] <- as_tsx_tibble(payload[[key]], cols)
  }
  out
}
