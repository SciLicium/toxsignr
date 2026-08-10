#' Projects
#'
#' @param q Free text over name, tsx_id and description.
#' @param status,project_type Optional filters.
#' @param limit Rows to return; `NULL` for all.
#' @param max_records Guard rail for `limit = NULL`.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_search_projects <- function(q = NULL, status = NULL, project_type = NULL,
                                limit = 100L, max_records = NULL,
                                client = default_client()) {
  rows <- paginate_pages(
    client, "/projects",
    list(q = q, status = status, project_type = project_type),
    limit = limit,
    max_records = max_records %||% client$max_records,
    stable_sort = NULL # this endpoint always sorts by created_at
  )
  as_tsx_tibble(rows, TSX_PROJECT_COLUMNS)
}

#' One project
#'
#' Takes a TOXsIgN id (`TSP000123`), not a UUID.
#'
#' @param project A `TSP...` id.
#' @param client A [tsx_client()].
#' @return A list.
#' @export
tsx_project <- function(project, client = default_client()) {
  tsx_get_json(client, paste0("/projects/", require_project_tsx_id(project)))
}

#' Assays under a project
#'
#' Accepts either a `TSP...` id or a UUID.
#'
#' @param project A `TSP...` id or UUID.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_project_assays <- function(project, client = default_client()) {
  uuid <- resolve_project_uuid(client, project)
  as_tsx_tibble(tsx_get_json(client, paste0("/projects/", uuid, "/assays")), TSX_ASSAY_COLUMNS)
}

#' Counts for a project
#'
#' @param project A `TSP...` id or UUID.
#' @param client A [tsx_client()].
#' @return A list: four scalars plus `by_omics` and `species_breakdown` tibbles.
#' @export
tsx_project_stats <- function(project, client = default_client()) {
  uuid <- resolve_project_uuid(client, project)
  payload <- tsx_get_json(client, paste0("/projects/", uuid, "/stats"))
  list(
    assay_count = payload$assay_count,
    signature_count = payload$signature_count,
    species_count = payload$species_count,
    tissue_count = payload$tissue_count,
    by_omics = as_tsx_tibble(payload$by_omics, c("type", "count")),
    species_breakdown = as_tsx_tibble(payload$species_breakdown, c("name", "count"))
  )
}

#' Genes, proteins and metabolites
#'
#' `tsx_genes(q = )` is a substring match on both symbol and Entrez id, so
#' `"TP53"` also returns `TP53BP1` and `tp53i11a`. Use [tsx_resolve_symbol()]
#' when you want exactly one gene.
#'
#' @param q Search text.
#' @param tax_id NCBI taxonomy id, e.g. `9606`.
#' @param limit Rows to return; `NULL` for all.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_genes <- function(q = NULL, tax_id = NULL, limit = 50L, client = default_client()) {
  entity_list(
    client, "/genes",
    c("entrez_id", "symbol", "tax_id", "ensembl_id", "homolog_group_id", "id"),
    list(q = q, tax_id = if (is.null(tax_id)) NULL else as.character(tax_id)), limit
  )
}

#' @rdname tsx_genes
#' @param gene_id Internal gene id.
#' @export
tsx_gene <- function(gene_id, client = default_client()) {
  tsx_get_json(client, paste0("/genes/", gene_id))
}

#' @rdname tsx_genes
#' @export
tsx_proteins <- function(q = NULL, limit = 50L, client = default_client()) {
  entity_list(
    client, "/proteins",
    c("uniprot_ac", "uniprot_id", "name", "ensp", "refseq", "id"),
    list(q = q), limit
  )
}

#' @rdname tsx_genes
#' @param protein_id Internal protein id.
#' @export
tsx_protein <- function(protein_id, client = default_client()) {
  tsx_get_json(client, paste0("/proteins/", protein_id))
}

#' @rdname tsx_genes
#' @export
tsx_metabolites <- function(q = NULL, limit = 50L, client = default_client()) {
  entity_list(
    client, "/metabolites",
    c("hmdb_id", "name", "chebi_id", "kegg_id", "pubchem_cid", "inchikey", "id"),
    list(q = q), limit
  )
}

#' @rdname tsx_genes
#' @param metabolite_id Internal metabolite id.
#' @export
tsx_metabolite <- function(metabolite_id, client = default_client()) {
  tsx_get_json(client, paste0("/metabolites/", metabolite_id))
}

entity_list <- function(client, path, columns, query, limit) {
  rows <- paginate_offset(
    client, path, query,
    limit = limit,
    page_size = tsx_limits$biology_limit_max,
    ceiling = tsx_limits$biology_limit_max,
    max_records = client$max_records
  )
  as_tsx_tibble(rows, columns)
}

#' Map a gene symbol to its Entrez id
#'
#' The server search is a substring match, so this filters for a
#' case-insensitive exact match and refuses to guess when a symbol is ambiguous
#' across species.
#'
#' @param symbol A gene symbol.
#' @param tax_id NCBI taxonomy id, e.g. `9606` for human.
#' @param client A [tsx_client()].
#' @return An Entrez id, as a string.
#' @examples
#' \dontrun{
#' tsx_resolve_symbol("TP53", tax_id = 9606)
#' }
#' @export
tsx_resolve_symbol <- function(symbol, tax_id = NULL, client = default_client()) {
  hits <- tsx_genes(q = symbol, tax_id = tax_id, limit = tsx_limits$biology_limit_max, client = client)
  if (!nrow(hits)) {
    tsx_abort_value(paste0("No gene matches the symbol ", encodeString(symbol, quote = '"')))
  }
  exact <- hits[tolower(hits$symbol) == tolower(trimws(symbol)), , drop = FALSE]
  if (!nrow(exact)) {
    tsx_abort_value(paste0(
      "No exact match for the symbol ", encodeString(symbol, quote = '"'),
      " (closest: ", paste(utils::head(hits$symbol, 5), collapse = ", "), ")"
    ))
  }
  if (nrow(exact) > 1) {
    tsx_abort_value(c(
      paste0(
        "The symbol ", encodeString(symbol, quote = '"'),
        " is ambiguous across ", nrow(exact), " genes."
      ),
      "i" = paste0("tax_id values: ", paste(sort(unique(exact$tax_id)), collapse = ", ")),
      "i" = "Pass tax_id to disambiguate, e.g. tax_id = 9606 for human."
    ))
  }
  as.character(exact$entrez_id[1])
}

#' Ontology terms
#'
#' This endpoint has **no offset**, so it cannot be paginated: at most `limit`
#' (<=500) rows come back per call, and hitting that ceiling warns because more
#' may exist.
#'
#' @param onto_type One of `biological`, `cell`, `cell_line`, `chemical`,
#'   `disease`, `experiment`, `species`, `tissue`.
#' @param q Search text.
#' @param limit Maximum rows (<=500).
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_ontology <- function(onto_type, q = NULL, limit = 50L, client = default_client()) {
  check_onto_type(onto_type)
  limit <- clamp(limit, tsx_limits$ontology_limit_max, "limit")
  rows <- tsx_get_json(client, paste0("/ontologies/", onto_type), list(q = q, limit = limit))
  if (length(rows) == limit) {
    tsx_warn(
      c(
        paste0("Got exactly limit = ", limit, " terms, and this endpoint has no offset."),
        "i" = paste0("There may be more - narrow with q, or raise limit (max ", tsx_limits$ontology_limit_max, ").")
      ),
      "toxsign_truncated"
    )
  }
  as_tsx_tibble(rows, c("onto_id", "name", "synonyms", "id"))
}

#' @rdname tsx_ontology
#' @param onto_id The ontology term id.
#' @export
tsx_ontology_entry <- function(onto_type, onto_id, client = default_client()) {
  check_onto_type(onto_type)
  tsx_get_json(client, paste0("/ontologies/", onto_type, "/", onto_id))
}

check_onto_type <- function(onto_type, call = rlang::caller_env()) {
  if (!onto_type %in% TSX_ONTOLOGY_TYPES) {
    tsx_abort_value(
      paste0(
        "onto_type must be one of ", paste(TSX_ONTOLOGY_TYPES, collapse = ", "),
        " (got ", encodeString(onto_type, quote = '"'), ")"
      ),
      call = call
    )
  }
  invisible(NULL)
}

TSX_SEARCH_INDEXES <- c("projects", "signatures", "genes", "proteins", "metabolites")

#' Full-text search across every index
#'
#' Unlike `tsx_search_signatures(q = )`, this *does* reach gene symbols.
#'
#' @param q Search text.
#' @param limit Results per index (<=50).
#' @param index Return a single tibble instead of a list of five.
#' @param client A [tsx_client()].
#' @return A named list of tibbles, or one tibble when `index` is given.
#' @export
tsx_search <- function(q, limit = 10L, index = NULL, client = default_client()) {
  if (!is.null(index) && !index %in% TSX_SEARCH_INDEXES) {
    tsx_abort_value(paste0(
      "index must be one of ", paste(TSX_SEARCH_INDEXES, collapse = ", "),
      " (got ", encodeString(index, quote = '"'), ")"
    ))
  }
  limit <- clamp(limit, tsx_limits$search_limit_max, "limit")
  payload <- tsx_get_json(client, "/search", list(q = q, limit = limit))
  frames <- lapply(TSX_SEARCH_INDEXES, function(key) as_tsx_tibble(payload[[key]]))
  names(frames) <- TSX_SEARCH_INDEXES
  if (is.null(index)) frames else frames[[index]]
}
