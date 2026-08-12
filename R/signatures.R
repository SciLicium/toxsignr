#' Search signatures
#'
#' `limit = NULL` fetches everything, subject to the `max_records` guard.
#'
#' Two defaults surprise people, both inherited from the API: **`has_deg` is
#' false**, so signatures with no differentially expressed genes are *included*;
#' and **`q` matches the signature name and tsx_id only, not gene symbols**. For
#' "which signatures involve gene X" use [tsx_signatures_by_gene()] or
#' [tsx_search()].
#'
#' @param q Free text over name and tsx_id.
#' @param signature_type e.g. `"TRANSCRIPTOMICS"`.
#' @param species_id,tissue_id,disease_id,cell_id,cell_line_id,chemical_id
#'   Ontology ids from [tsx_signature_facets()]. Vectors are allowed.
#' @param exp_type e.g. `"INVITRO"`.
#' @param has_deg Keep only signatures that have differentially expressed genes.
#' @param order_by e.g. `"recent"`.
#' @param limit Rows to return; `NULL` for all.
#' @param page_size Rows per request (max 100).
#' @param max_records Guard rail for `limit = NULL`.
#' @param progress Show a progress bar while paging.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @examples
#' \dontrun{
#' tsx_search_signatures(q = "doxorubicin", has_deg = TRUE, limit = 20)
#' }
#' @export
tsx_search_signatures <- function(q = NULL,
                                  signature_type = NULL,
                                  species_id = NULL,
                                  tissue_id = NULL,
                                  disease_id = NULL,
                                  cell_id = NULL,
                                  cell_line_id = NULL,
                                  exp_type = NULL,
                                  chemical_id = NULL,
                                  has_deg = NULL,
                                  order_by = NULL,
                                  limit = 100L,
                                  page_size = tsx_limits$page_size_max,
                                  max_records = NULL,
                                  progress = interactive(),
                                  client = default_client()) {
  query <- list(
    q = q,
    signature_type = signature_type,
    species_id = collapse_ids(species_id),
    tissue_id = collapse_ids(tissue_id),
    disease_id = collapse_ids(disease_id),
    cell_id = collapse_ids(cell_id),
    cell_line_id = collapse_ids(cell_line_id),
    exp_type = exp_type,
    chemical_id = collapse_ids(chemical_id),
    has_deg = has_deg,
    order_by = order_by
  )
  rows <- paginate_pages(
    client, "/signatures", query,
    limit = limit, page_size = page_size,
    max_records = max_records %||% client$max_records,
    progress = progress
  )
  as_tsx_tibble(rows, TSX_SIGNATURE_COLUMNS)
}

# The API takes comma-separated ids; callers pass a vector.
collapse_ids <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  paste(as.character(x), collapse = ",")
}

#' Available filter values, with counts
#'
#' Build pickers from this rather than hard-coding ontology ids.
#'
#' @param client A [tsx_client()].
#' @return A named list of tibbles: `species`, `tissues`, `diseases`, `cells`,
#'   `cell_lines`, `chemicals` (`id`/`name`/`count`) and `exp_types`
#'   (`value`/`count`).
#' @export
tsx_signature_facets <- function(client = default_client()) {
  facets_to_tibbles(tsx_get_json(client, "/signatures/facets"))
}

#' Repository-wide statistics
#'
#' @param client A [tsx_client()].
#' @return A list: `totals` plus five distribution tibbles.
#' @export
tsx_overview <- function(client = default_client()) {
  payload <- tsx_get_json(client, "/signatures/overview")
  list(
    totals = payload$totals %||% list(),
    by_omics_type = as_tsx_tibble(payload$by_omics_type, c("type", "count")),
    by_exp_type = as_tsx_tibble(payload$by_exp_type, c("type", "count")),
    by_species = as_tsx_tibble(payload$by_species, c("id", "name", "count")),
    by_tissue = as_tsx_tibble(payload$by_tissue, c("id", "name", "count")),
    top_compounds = as_tsx_tibble(payload$top_compounds, c("id", "name", "count"))
  )
}

#' Signatures in which a gene moves
#'
#' The API needs an Entrez id; `symbol` is client-side sugar resolved through
#' [tsx_resolve_symbol()], which insists on an unambiguous exact match.
#'
#' This endpoint exposes no sort order, so paging past the first page
#' deduplicates on `id` and warns when rows were dropped.
#'
#' @param entrez_id NCBI Entrez id.
#' @param symbol Gene symbol, resolved to an Entrez id for you.
#' @param tax_id NCBI taxonomy id, e.g. `9606`. Needed when a symbol is
#'   ambiguous across species.
#' @param regulation `"UP"`, `"DOWN"` or `"BOTH"`. Note `/entities` uses `"INT"`
#'   where this uses `"BOTH"`.
#' @param signature_type,species_id Optional filters.
#' @param limit Rows to return; `NULL` for all.
#' @param max_records Guard rail for `limit = NULL`.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_signatures_by_gene <- function(entrez_id = NULL,
                                   symbol = NULL,
                                   tax_id = NULL,
                                   regulation = "UP",
                                   signature_type = NULL,
                                   species_id = NULL,
                                   limit = 100L,
                                   max_records = NULL,
                                   client = default_client()) {
  regulation <- toupper(regulation)
  if (!regulation %in% TSX_BY_GENE_REGULATIONS) {
    tsx_abort_value(paste0(
      "regulation must be one of ", paste(TSX_BY_GENE_REGULATIONS, collapse = ", "),
      " for by-gene (got ", encodeString(regulation, quote = '"'), ")"
    ))
  }
  if (is.null(entrez_id) && is.null(symbol)) {
    tsx_abort_value("Pass entrez_id or symbol.")
  }
  if (is.null(entrez_id)) {
    entrez_id <- tsx_resolve_symbol(symbol, tax_id = tax_id, client = client)
  }

  rows <- paginate_pages(
    client, "/signatures/by-gene",
    list(
      entrez_id = as.character(entrez_id),
      regulation = regulation,
      signature_type = signature_type,
      species_id = species_id
    ),
    limit = limit,
    max_records = max_records %||% client$max_records,
    stable_sort = NULL, # no order_by on this endpoint
    dedupe_key = "id"
  )
  as_tsx_tibble(rows, TSX_SIGNATURE_COLUMNS)
}

#' One signature
#'
#' Takes a TOXsIgN id (`TSS000123`), not a UUID - the API accepts only the
#' former here, and there is no reverse lookup.
#'
#' @param signature A `TSS...` id.
#' @param client A [tsx_client()].
#' @return A list.
#' @export
tsx_signature <- function(signature, client = default_client()) {
  tsx_get_json(client, paste0("/signatures/", require_signature_tsx_id(signature)))
}

#' Gene list for a signature
#'
#' Accepts either a `TSS...` id or a UUID.
#'
#' The server fills `symbol` from its gene table, so it is populated here even
#' though the underlying files hold only Entrez ids. It stays `NA` only for an
#' id the server does not know.
#'
#' Note this differs from [tsx_signature_files()], which parses those files
#' verbatim and therefore yields no symbol.
#'
#' @param signature A `TSS...` id or UUID.
#' @param regulation `"UP"`, `"DOWN"` or `"INT"` (interrogated).
#' @param limit Rows to return; `NULL` for all.
#' @param client A [tsx_client()].
#' @return A tibble of `entrez_id` and `symbol`.
#' @export
tsx_signature_entities <- function(signature,
                                   regulation = "UP",
                                   limit = NULL,
                                   client = default_client()) {
  regulation <- toupper(regulation)
  if (!regulation %in% TSX_ENTITY_REGULATIONS) {
    tsx_abort_value(paste0(
      "regulation must be one of ", paste(TSX_ENTITY_REGULATIONS, collapse = ", "),
      " (got ", encodeString(regulation, quote = '"'), ")"
    ))
  }
  uuid <- resolve_signature_uuid(client, signature)
  rows <- paginate_offset(
    client, paste0("/signatures/", uuid, "/entities"),
    list(regulation = regulation),
    limit = limit,
    page_size = tsx_limits$entities_limit_max,
    ceiling = tsx_limits$entities_limit_max,
    max_records = client$max_records
  )
  as_tsx_tibble(rows, c("entrez_id", "symbol"))
}

#' Volcano-plot points for a signature
#'
#' The cutoffs the server applied are attached as attributes (`total`,
#' `returned`, `thinned`, `fc_cutoff`, `p_cutoff`).
#'
#' @param signature A `TSS...` id or UUID.
#' @param max_points Maximum points to return (100-50000).
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_signature_expression <- function(signature,
                                     max_points = 5000L,
                                     client = default_client()) {
  uuid <- resolve_signature_uuid(client, signature)
  max_points <- clamp(max_points, tsx_limits$expression_max_points_max, "max_points")
  payload <- tsx_get_json(
    client, paste0("/signatures/", uuid, "/expression"),
    list(max_points = max_points)
  )
  out <- as_tsx_tibble(
    payload$points,
    c("entrez_id", "symbol", "log2fc", "pvalue", "padj", "regulation")
  )
  thresholds <- payload$thresholds %||% list()
  attr(out, "total") <- payload$total
  attr(out, "returned") <- payload$returned
  attr(out, "thinned") <- payload$thinned
  attr(out, "fc_cutoff") <- thresholds$fc_cutoff
  attr(out, "p_cutoff") <- thresholds$p_cutoff
  out
}

#' Adverse Outcome Pathways linked to a signature
#'
#' Slow: the server calls AOP-Wiki once per link.
#'
#' @param signature A `TSS...` id or UUID.
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_signature_aops <- function(signature, client = default_client()) {
  uuid <- resolve_signature_uuid(client, signature)
  payload <- tsx_get_json(client, paste0("/signatures/", uuid, "/aops"), profile = "aop")
  rows <- lapply(payload %||% list(), function(link) {
    detail <- link$aop_detail %||% list()
    list(
      aop_id = link$aop_id, title = detail$title, ke_id = link$ke_id,
      confidence = link$confidence, source = link$source,
      is_reviewed = link$is_reviewed, aopwiki_url = detail$aopwiki_url, id = link$id
    )
  })
  as_tsx_tibble(rows, c(
    "aop_id", "title", "ke_id", "confidence", "source",
    "is_reviewed", "aopwiki_url", "id"
  ))
}

#' One AOP from AOP-Wiki
#'
#' @param aop_id Numeric AOP id.
#' @param client A [tsx_client()].
#' @return A list, with `key_events` as a tibble.
#' @export
tsx_aop <- function(aop_id, client = default_client()) {
  payload <- tsx_get_json(
    client, paste0("/signatures/aops/", as.integer(aop_id)),
    profile = "aop"
  )
  payload$key_events <- as_tsx_tibble(payload$key_events, c("ke_id", "title", "type"))
  payload
}
