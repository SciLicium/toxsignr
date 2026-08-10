#' Connectivity mapping against your own gene list
#'
#' Rank repository signatures by how their regulation matches yours. Submit
#' genes three ways: vectors (`up`/`down`), a DEG table (`deg`, a data frame or
#' a path to a TSV/CSV/Excel file, with columns detected automatically), or an
#' existing signature (`signature`).
#'
#' `score` is signed and in `[-1, 1]`; **negative means anti-correlated**, which
#' is usually the interesting end. `pvalue` is a hypergeometric test on
#' concordant overlap. Rows keep the server's ordering - p-value, then score,
#' then concordant overlap - so do not re-sort if you want that ranking.
#'
#' The result is a tibble carrying its query summary, printed as a header. Watch
#' for two things it reports:
#'
#' * **unresolved identifiers** - dropped from scoring
#' * **`capped`** - the ranking covers the top 1000 pre-ranked candidates rather
#'   than the whole repository. This fires for nearly every real query.
#'
#' Both also raise classed warnings (`toxsign_unresolved_genes`,
#' `toxsign_capped_results`) so a pipeline can escalate them.
#'
#' @param up,down Gene symbols or Entrez ids.
#' @param deg A DEG data frame, or a path to a delimited file. Gene column is
#'   detected from `symbol`/`gene_symbol`/`entrez_id`; direction from
#'   `direction`/`regulation`, or from the sign of `log2FoldChange` (DESeq2) or
#'   `logFC` (edgeR, limma).
#' @param signature Compare an existing signature instead of your own genes.
#'   Mutually exclusive with `up`/`down`/`deg`.
#' @param gene_col,direction_col,lfc_col Override column detection.
#' @param lfc_threshold Genes with `abs(log2FC)` at or below this are dropped.
#' @param signature_type,species_id Restrict what is compared against.
#' @param top_n Results to return (max 200).
#' @param min_overlap Minimum overlapping genes for a signature to be scored.
#' @param cross_species Expand the query through orthologues.
#' @param on_unresolved `"warn"` (default), `"error"` or `"ignore"`.
#' @param client A [tsx_client()].
#'
#' @return A `toxsign_compare` tibble. [tsx_query_summary()] returns the summary.
#' @examples
#' \dontrun{
#' hits <- tsx_compare(deg = "my_deseq2_results.tsv", top_n = 50)
#' hits[, c("tsx_id", "chemical", "species_name", "score", "pvalue")]
#'
#' tsx_compare(up = c("TP53", "CDKN1A"), down = c("CCNB1", "AURKA"))
#' }
#' @export
tsx_compare <- function(up = NULL,
                        down = NULL,
                        deg = NULL,
                        signature = NULL,
                        gene_col = NULL,
                        direction_col = NULL,
                        lfc_col = NULL,
                        lfc_threshold = 0,
                        signature_type = NULL,
                        species_id = NULL,
                        top_n = 25L,
                        min_overlap = 1L,
                        cross_species = FALSE,
                        on_unresolved = c("warn", "error", "ignore"),
                        client = default_client()) {
  on_unresolved <- match.arg(on_unresolved)
  top_n <- clamp(top_n, tsx_limits$compare_top_n_max, "top_n")
  min_overlap <- clamp(min_overlap, tsx_limits$compare_min_overlap_max, "min_overlap")

  body <- build_query_body(
    client, signature, up, down, deg,
    gene_col, direction_col, lfc_col, lfc_threshold
  )
  body <- c(body, list(
    signature_type = signature_type,
    species_id = species_id,
    top_n = top_n,
    min_overlap = min_overlap,
    cross_species = cross_species
  ))
  body <- unbox_scalars(
    body,
    c("signature_type", "species_id", "top_n", "min_overlap", "cross_species")
  )

  payload <- tsx_post_json(client, "/signatures/compare", body, profile = "heavy")
  summary <- payload$query %||% list()
  results <- payload$results %||% list()
  report_query_summary(summary, length(results), top_n, on_unresolved)

  out <- as_tsx_tibble(results, TSX_COMPARE_COLUMNS)
  if (nrow(out)) {
    out$chemical <- vapply(out$chemical_names, function(x) paste(x, collapse = "; "), character(1))
  }
  new_compare_result(out, summary)
}

new_compare_result <- function(x, summary) {
  attr(x, "query") <- summary
  class(x) <- c("toxsign_compare", class(x))
  x
}

#' The query summary attached to a comparison
#'
#' @param x A result from [tsx_compare()] or [tsx_predict_aops()].
#' @return A list: `resolved_up`, `resolved_down`, `unresolved`,
#'   `candidates_scored`, `capped`, `cross_species`.
#' @export
tsx_query_summary <- function(x) {
  summary <- attr(x, "query")
  if (is.null(summary)) {
    tsx_abort_value(
      c(
        "This object carries no query summary.",
        "i" = "Read it from the object tsx_compare() returned, before subsetting."
      )
    )
  }
  summary
}

#' @export
print.toxsign_compare <- function(x, ...) {
  summary <- attr(x, "query") %||% list()
  unresolved <- length(unlist(summary$unresolved %||% list()))
  scored <- as.integer(summary$candidates_scored %||% 0L)

  cli::cli_text(
    "{.strong TOXsIgN compare} - {.val {scored}} candidates scored, ",
    "{.val {nrow(x)}} returned"
  )
  cli::cli_text(
    "query: {.val {summary$resolved_up %||% 0L}} UP / ",
    "{.val {summary$resolved_down %||% 0L}} DOWN resolved",
    if (unresolved) ", {.val {unresolved}} unresolved" else "",
    if (isTRUE(summary$capped)) ", {.emph capped}" else ""
  )
  NextMethod()
}

#' Pairwise similarity between signatures
#'
#' @param signatures Between 2 and 25 `TSS...` ids or UUIDs.
#' @param form `"wide"` for a square score matrix, `"long"` for one row per pair
#'   with every metric.
#' @param client A [tsx_client()].
#' @return A matrix or a tibble.
#' @export
tsx_compare_matrix <- function(signatures, form = c("wide", "long"),
                               client = default_client()) {
  form <- match.arg(form)
  ids <- vapply(signatures, function(s) resolve_signature_uuid(client, s), character(1))
  if (length(ids) < tsx_limits$matrix_signatures_min ||
    length(ids) > tsx_limits$matrix_signatures_max) {
    tsx_abort_value(paste0(
      "tsx_compare_matrix() takes between ", tsx_limits$matrix_signatures_min,
      " and ", tsx_limits$matrix_signatures_max, " signatures (got ", length(ids), ")"
    ))
  }

  payload <- tsx_post_json(
    client, "/signatures/compare-matrix",
    list(signature_ids = unname(ids)), profile = "heavy"
  )
  labels <- vapply(payload$signatures %||% list(), function(s) as.character(s$tsx_id), character(1))
  matrix_rows <- payload$matrix %||% list()

  if (identical(form, "wide")) {
    scores <- vapply(matrix_rows, function(row) {
      vapply(row, function(cell) as.numeric(cell$score %||% NA_real_), numeric(1))
    }, numeric(length(labels)))
    out <- t(scores)
    dimnames(out) <- list(labels, labels)
    return(out)
  }

  rows <- list()
  for (i in seq_along(matrix_rows)) {
    for (j in seq_along(matrix_rows[[i]])) {
      cell <- matrix_rows[[i]][[j]] %||% list()
      rows[[length(rows) + 1L]] <- c(list(row = labels[i], col = labels[j]), cell)
    }
  }
  as_tsx_tibble(rows, c("row", "col", "score", "concordant", "discordant", "jaccard", "pvalue"))
}
