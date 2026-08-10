#' Connect to a TOXsIgN instance
#'
#' A token is optional: without one you reach every public signature, which is
#' almost all of them. Supply one to also see your own non-public projects.
#'
#' Resolution order for both settings is the explicit argument, then the
#' environment (`TOXSIGN_API_KEY` / `TOXSIGN_BASE_URL`), then the config file
#' profile, then the default.
#'
#' @param base_url Instance host. Give the host only; `/api/v1` is appended for
#'   you, and stripped if you paste it in anyway.
#' @param token A personal API key (`tsx_...`), generated under
#'   Settings -> API keys in the web app.
#' @param profile Config file profile to read.
#' @param max_records Guard rail for `limit = NULL` calls. `NULL` uses
#'   `tsx_limits$default_max_records`; `0` disables it.
#' @param max_tries Attempts per request, including the first.
#'
#' @return A `toxsign_client` object.
#' @examples
#' \dontrun{
#' tsx <- tsx_client()
#' tsx_whoami(tsx)
#' }
#' @export
tsx_client <- function(base_url = NULL,
                       token = NULL,
                       profile = NULL,
                       max_records = NULL,
                       max_tries = 5L) {
  settings <- resolve_settings(base_url, token, profile, max_records)

  structure(
    list(
      base_url = settings$base_url,
      api_root = paste0(settings$base_url, "/api/v1"),
      profile = settings$profile,
      max_records = settings$max_records,
      max_tries = as.integer(max_tries),
      # In an environment rather than the list, so the token cannot be printed
      # or serialised by accident.
      .secret = local({
        e <- new.env(parent = emptyenv())
        e$token <- settings$token
        e
      }),
      # Memoised TSS/TSP -> UUID lookups, for the lifetime of this client.
      .ids = new.env(parent = emptyenv())
    ),
    class = "toxsign_client"
  )
}

#' @export
print.toxsign_client <- function(x, ...) {
  cli::cli_text("{.cls toxsign_client} {.url {x$base_url}}")
  cli::cli_text(
    "authenticated: {.val {!is.null(x$.secret$token)}}",
    if (!is.null(x$profile)) " | profile: {.val {x$profile}}" else ""
  )
  invisible(x)
}

#' Default client for the session
#'
#' Every function takes `client =` and defaults to this, so most code never has
#' to mention a client at all. The instance is cached per session; call
#' [tsx_client()] directly to get a fresh one.
#'
#' @return A `toxsign_client`.
#' @keywords internal
default_client <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) cached <<- tsx_client()
    cached
  }
})

#' Who the current token belongs to
#'
#' The cheapest way to check that a key is valid and unrevoked.
#'
#' @param client A [tsx_client()].
#' @return A list, or `NULL` when anonymous.
#' @export
tsx_whoami <- function(client = default_client()) {
  if (is.null(client$.secret$token)) {
    return(NULL)
  }
  tsx_get_json(client, "/auth/me")
}

#' Raw API access
#'
#' Escape hatches for endpoints this package has not wrapped yet. Paths are
#' relative to `/api/v1`.
#'
#' @param path Path such as `"/signatures/facets"`.
#' @param query Named list of query parameters.
#' @param body Named list, serialised as JSON.
#' @param client A [tsx_client()].
#' @return The parsed response.
#' @export
tsx_get <- function(path, query = list(), client = default_client()) {
  tsx_get_json(client, path, query)
}

#' @rdname tsx_get
#' @export
tsx_post <- function(path, body = list(), client = default_client()) {
  tsx_post_json(client, path, body)
}
