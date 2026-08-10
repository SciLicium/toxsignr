#' The ChemPSy chemical map
#'
#' A precomputed 2-D projection of compounds. The timestamp of the last rebuild
#' is attached as the `computed_at` attribute.
#'
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_chempsy_spatial <- function(client = default_client()) {
  payload <- tsx_get_json(client, "/chempsy/spatial")
  out <- as_tsx_tibble(
    payload$points,
    c("chemical_id", "name", "x", "y", "species_name", "n_signatures")
  )
  attr(out, "computed_at") <- payload$computed_at
  out
}

#' Predict Adverse Outcome Pathways for a gene list
#'
#' Read-across from the nearest signatures. Takes the same three input forms as
#' [tsx_compare()].
#'
#' @inheritParams tsx_compare
#' @param top_k Neighbours to consider (<=500).
#' @param top_n AOPs to return (<=100).
#' @return A tibble; [tsx_query_summary()] returns the query summary.
#' @export
tsx_predict_aops <- function(up = NULL,
                             down = NULL,
                             deg = NULL,
                             signature = NULL,
                             gene_col = NULL,
                             direction_col = NULL,
                             lfc_col = NULL,
                             lfc_threshold = 0,
                             signature_type = NULL,
                             species_id = NULL,
                             top_k = 100L,
                             top_n = 15L,
                             on_unresolved = c("warn", "error", "ignore"),
                             client = default_client()) {
  on_unresolved <- match.arg(on_unresolved)
  top_k <- clamp(top_k, tsx_limits$prediction_top_k_max, "top_k")
  top_n <- clamp(top_n, tsx_limits$prediction_top_n_max, "top_n")

  body <- build_query_body(
    client, signature, up, down, deg,
    gene_col, direction_col, lfc_col, lfc_threshold
  )
  body <- c(body, list(
    signature_type = signature_type, species_id = species_id,
    top_k = top_k, top_n = top_n
  ))
  body <- unbox_scalars(body, c("signature_type", "species_id", "top_k", "top_n"))

  payload <- tsx_post_json(client, "/chempsy/prediction", body, profile = "heavy")
  predictions <- payload$predictions %||% list()
  report_query_summary(payload$query %||% list(), length(predictions), top_n, on_unresolved)

  out <- as_tsx_tibble(predictions, c("aop_id", "title", "score", "n_support", "aopwiki_url"))
  attr(out, "query") <- c(
    payload$query %||% list(),
    list(n_neighbors = payload$n_neighbors, n_informative = payload$n_informative)
  )
  out
}

#' Compounds with data in more than one species
#'
#' @param client A [tsx_client()].
#' @return A tibble.
#' @export
tsx_cross_species_compounds <- function(client = default_client()) {
  payload <- tsx_get_json(client, "/cross-species/compounds")
  rows <- if (is.list(payload) && !is.null(payload$items)) payload$items else payload
  as_tsx_tibble(rows, c("chemical_id", "name", "species_name", "signature_count"))
}

#' How conserved a compound's response is between species
#'
#' @param chemical_id An ontology chemical id.
#' @param client A [tsx_client()].
#' @return A list: `compound`, `species_a`, `species_b`, `all_species` and
#'   `genes` tibbles, `counts`, and `truncated`.
#' @export
tsx_cross_species <- function(chemical_id, client = default_client()) {
  payload <- tsx_get_json(client, paste0("/cross-species/", chemical_id))
  list(
    compound = payload$compound %||% list(),
    species_a = payload$species_a %||% list(),
    species_b = payload$species_b %||% list(),
    all_species = as_tsx_tibble(payload$all_species),
    genes = as_tsx_tibble(payload$genes, c(
      "symbol", "entrez_id", "homolog_group_id",
      "regulation_a", "regulation_b", "conserved"
    )),
    counts = payload$counts %||% list(),
    truncated = isTRUE(payload$truncated)
  )
}

#' The AOP network
#'
#' @param client A [tsx_client()].
#' @return A list of `nodes` and `edges` tibbles.
#' @export
tsx_aop_network <- function(client = default_client()) {
  payload <- tsx_get_json(client, "/aop-network")
  list(
    nodes = as_tsx_tibble(payload$nodes, c("id", "label", "type", "count")),
    edges = as_tsx_tibble(payload$edges, c("source", "target", "weight"))
  )
}
