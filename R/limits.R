#' Server-side ceilings, mirrored client-side
#'
#' Used to clamp arguments before a request goes out - a clamp with a warning is
#' friendlier than a 422 from the API. Kept in sync with `docs/api-contract.md`
#' in the TOXsIgN repository; the contract test fails when the live schema
#' disagrees.
#'
#' @format A named list.
#' @export
tsx_limits <- list(
  # Envelope A: /signatures, /signatures/by-gene, /projects
  page_size_max = 100L,
  # Envelope B: /genes, /proteins, /metabolites
  biology_limit_max = 200L,
  # Envelope B': /signatures/{uuid}/entities
  entities_limit_max = 5000L,
  # Envelope C: /ontologies/{type} - no offset, so this is a hard ceiling
  ontology_limit_max = 500L,
  search_limit_max = 50L,
  expression_max_points_max = 50000L,
  expression_max_points_min = 100L,
  compare_top_n_max = 200L,
  compare_min_overlap_max = 1000L,
  matrix_signatures_min = 2L,
  matrix_signatures_max = 25L,
  prediction_top_k_max = 500L,
  prediction_top_n_max = 100L,
  # How many candidates the similarity search scores before truncating. When a
  # response reports capped = TRUE the ranking covers this many pre-ranked
  # candidates, not the repository. On live data this fires for nearly every
  # query, so it must never be swallowed.
  similarity_candidate_cap = 1000L,
  # Guard against accidentally pulling hundreds of thousands of rows.
  default_max_records = 10000L
)

#' Valid ontology types
#' @keywords internal
TSX_ONTOLOGY_TYPES <- c(
  "biological", "cell", "cell_line", "chemical",
  "disease", "experiment", "species", "tissue"
)

# /entities and /by-gene disagree on the third value; we validate rather than
# silently translate, so users learn the API and not our dialect.
TSX_ENTITY_REGULATIONS <- c("UP", "DOWN", "INT")
TSX_BY_GENE_REGULATIONS <- c("UP", "DOWN", "BOTH")
