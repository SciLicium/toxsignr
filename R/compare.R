#' Turning a DEG list into a compare payload
#'
#' @keywords internal
#' @name toxsignr-compare-internal
NULL

# Ordered by preference. Matching is case-insensitive and ignores separators, so
# "Gene.Symbol", "gene_symbol" and "GeneSymbol" all land on the same candidate.
TSX_GENE_COLUMNS <- c("symbol", "genesymbol", "gene", "entrezid", "entrez", "geneid", "geneids")
TSX_DIRECTION_COLUMNS <- c("direction", "regulation", "sign", "updown")
TSX_LFC_COLUMNS <- c("log2fc", "log2foldchange", "logfc", "log2foldchange", "lfc")
TSX_SIGNIFICANCE_COLUMNS <- c("padj", "fdr", "adjpval", "adjpvalue", "qvalue")

TSX_UP_TOKENS <- c("up", "u", "1", "+1", "+", "true", "upregulated", "increased")
TSX_DOWN_TOKENS <- c("down", "d", "-1", "-", "false", "downregulated", "decreased")

norm_name <- function(x) gsub("[^a-z0-9]", "", tolower(x))

pick_column <- function(data, candidates) {
  lookup <- stats::setNames(names(data), norm_name(names(data)))
  for (candidate in candidates) {
    if (!is.na(lookup[candidate]) && !is.null(lookup[[candidate]])) {
      return(unname(lookup[candidate]))
    }
  }
  NULL
}

#' Normalise a gene vector to the strings the API expects
#'
#' Numbers are formatted without scientific notation: `1e+05` would otherwise be
#' sent as a symbol and come straight back in `unresolved`. This is the single
#' most common R-specific trap with this API.
#'
#' @param values A character or numeric vector.
#' @return A character vector, deduplicated and stripped of blanks.
#' @keywords internal
as_gene_tokens <- function(values) {
  if (is.null(values) || !length(values)) {
    return(character(0))
  }
  tokens <- if (is.numeric(values)) {
    ifelse(
      values == round(values),
      format(values, scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
      format(values, scientific = FALSE, trim = TRUE)
    )
  } else {
    as.character(values)
  }
  tokens <- trimws(tokens)
  tokens <- tokens[!is.na(tokens) & nzchar(tokens) & !toupper(tokens) %in% c("NA", "NAN", "NONE")]
  unique(tokens)
}

#' Read a DEG table, sniffing the delimiter
#' @keywords internal
read_deg_table <- function(source, call = rlang::caller_env()) {
  if (!file.exists(source)) {
    tsx_abort_value(paste0("no such file: ", source), call = call)
  }
  readr::read_delim(
    source,
    delim = NULL,
    show_col_types = FALSE,
    progress = FALSE,
    name_repair = "minimal"
  )
}

#' Split a DEG table into up and down gene vectors
#' @keywords internal
split_deg_table <- function(deg, gene_col = NULL, direction_col = NULL,
                            lfc_col = NULL, lfc_threshold = 0,
                            call = rlang::caller_env()) {
  if (!nrow(deg)) {
    return(list(up = character(0), down = character(0)))
  }

  gene <- gene_col %||% pick_column(deg, TSX_GENE_COLUMNS)
  if (is.null(gene)) {
    tsx_abort_value(
      c(
        "Could not find a gene column.",
        "x" = paste0("Columns present: ", paste(names(deg), collapse = ", ")),
        "i" = paste0("Expected one of: ", paste(TSX_GENE_COLUMNS, collapse = ", ")),
        "i" = "Or pass gene_col explicitly."
      ),
      call = call
    )
  }

  direction <- direction_col %||% pick_column(deg, TSX_DIRECTION_COLUMNS)
  lfc <- lfc_col %||% pick_column(deg, TSX_LFC_COLUMNS)

  if (is.null(direction) && is.null(lfc)) {
    tsx_abort_value(
      c(
        "Could not work out the direction of regulation.",
        "x" = paste0("Columns present: ", paste(names(deg), collapse = ", ")),
        "i" = paste0("Expected a direction column (", paste(TSX_DIRECTION_COLUMNS, collapse = ", "), ")"),
        "i" = paste0("or a log2 fold change (", paste(TSX_LFC_COLUMNS, collapse = ", "), ")."),
        "i" = "Or pass direction_col / lfc_col explicitly."
      ),
      call = call
    )
  }

  sig <- pick_column(deg, TSX_SIGNIFICANCE_COLUMNS)
  if (!is.null(sig)) {
    tsx_warn(
      c(
        paste0("The table has a ", encodeString(sig, quote = '"'), " column but this package does not filter on significance."),
        "i" = paste0("Every row is submitted. Filter first, e.g. deg[deg$", sig, " < 0.05, ].")
      ),
      "toxsign_unfiltered",
      call = call
    )
  }

  if (!is.null(direction)) {
    tokens <- tolower(trimws(as.character(deg[[direction]])))
    up_mask <- tokens %in% TSX_UP_TOKENS
    down_mask <- tokens %in% TSX_DOWN_TOKENS
    if (!any(up_mask | down_mask)) {
      tsx_abort_value(
        paste0(
          "Column ", encodeString(direction, quote = '"'),
          " holds no recognisable direction values (saw ",
          paste(utils::head(unique(tokens), 5), collapse = ", "),
          "); expected up/down or +/-1"
        ),
        call = call
      )
    }
  } else {
    values <- suppressWarnings(as.numeric(deg[[lfc]]))
    up_mask <- !is.na(values) & values > lfc_threshold
    down_mask <- !is.na(values) & values < -lfc_threshold
  }

  list(
    up = as_gene_tokens(deg[[gene]][up_mask]),
    down = as_gene_tokens(deg[[gene]][down_mask])
  )
}

# Reject impossible combinations before any network call: resolving `signature`
# to a UUID costs a request, and failing afterwards is just rude.
check_exclusive <- function(signature, up, down, deg, call = rlang::caller_env()) {
  gave_lists <- !is.null(up) || !is.null(down) || !is.null(deg)
  if (!is.null(signature) && gave_lists) {
    tsx_abort_value(
      c(
        "Pass either signature or up/down/deg, not both.",
        "i" = "With a signature the server ignores the gene lists entirely."
      ),
      call = call
    )
  }
  if (!is.null(deg) && (!is.null(up) || !is.null(down))) {
    tsx_abort_value("Pass either deg or up/down, not both.", call = call)
  }
  if (is.null(signature) && is.null(deg) && is.null(up) && is.null(down)) {
    tsx_abort_value(
      "No gene identifiers to submit - pass up/down, a deg table, or signature.",
      call = call
    )
  }
  invisible(NULL)
}

build_query_body <- function(client, signature, up, down, deg,
                             gene_col, direction_col, lfc_col, lfc_threshold,
                             call = rlang::caller_env()) {
  check_exclusive(signature, up, down, deg, call = call)

  if (!is.null(signature)) {
    return(list(signature_id = jsonlite::unbox(resolve_signature_uuid(client, signature, call = call))))
  }

  if (!is.null(deg)) {
    table <- if (is.character(deg) && length(deg) == 1) read_deg_table(deg, call = call) else deg
    if (!is.data.frame(table)) {
      tsx_abort_value("deg must be a data frame or a file path", call = call)
    }
    split <- split_deg_table(table, gene_col, direction_col, lfc_col, lfc_threshold, call = call)
  } else {
    split <- list(up = as_gene_tokens(up), down = as_gene_tokens(down))
  }

  if (!length(split$up) && !length(split$down)) {
    tsx_abort_value("No gene identifiers survived filtering - nothing to submit.", call = call)
  }
  # Plain character vectors: with auto_unbox = FALSE jsonlite renders these as
  # JSON arrays even at length 1, which is what the API wants. Wrapping them in
  # as.list() would instead produce [["TP53"], ["MYC"]] and 422.
  list(up = split$up, down = split$down)
}

# Surface everything the server flagged. Silence here is a bug: `capped` fires
# on nearly every real query, and a user who does not see it believes their
# ranking is exhaustive.
report_query_summary <- function(summary, n_results, top_n, on_unresolved,
                                 call = rlang::caller_env()) {
  unresolved <- unlist(summary$unresolved %||% list())
  resolved_up <- as.integer(summary$resolved_up %||% 0L)
  resolved_down <- as.integer(summary$resolved_down %||% 0L)

  if (length(unresolved) && !identical(on_unresolved, "ignore")) {
    total <- resolved_up + resolved_down + length(unresolved)
    shown <- paste(utils::head(unresolved, 5), collapse = ", ")
    more <- if (length(unresolved) > 5) paste0(", ...+", length(unresolved) - 5) else ""
    msg <- paste0(
      length(unresolved), "/", total,
      " identifiers did not match any gene and were dropped from scoring: ",
      shown, more
    )
    if (identical(on_unresolved, "error")) {
      tsx_abort_value(msg, call = call)
    }
    tsx_warn(msg, "toxsign_unresolved_genes", call = call)
  }

  if (isTRUE(summary$capped)) {
    tsx_warn(
      c(
        paste0(
          "The ranking covers only the ",
          format(as.integer(summary$candidates_scored %||% 0L), big.mark = ","),
          " best candidates pre-ranked by concordant overlap, not the whole repository."
        ),
        "i" = "Raise min_overlap, or narrow with species_id / signature_type, for an exhaustive ranking."
      ),
      "toxsign_capped_results",
      call = call
    )
  }

  if (resolved_up == 0L && resolved_down == 0L) {
    tsx_warn(
      c(
        "No identifier resolved, so the result is empty.",
        "i" = "Check the gene column, and whether you submitted symbols or Entrez ids."
      ),
      "toxsign_empty_query",
      call = call
    )
  } else if (n_results >= top_n) {
    tsx_warn(
      paste0(
        "Exactly top_n = ", top_n, " results came back; there are probably more. ",
        "Raise top_n to see further down the ranking."
      ),
      "toxsign_truncated",
      call = call
    )
  }
  invisible(NULL)
}
