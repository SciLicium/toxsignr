#' Resolving between TOXsIgN ids and UUIDs
#'
#' The API is split down the middle: `GET /signatures/{id}` takes a `TSS...` and
#' 404s on a UUID, while every sub-resource (`/entities`, `/expression`,
#' `/download`, `/aops`) takes a UUID and 404s on a `TSS...`. Projects are the
#' same story with `TSP...`.
#'
#' Users copy `TSS463956` out of the web UI, so every function here accepts
#' either form and resolves transparently, memoised per client.
#'
#' @keywords internal
#' @name toxsignr-ids
NULL

TSX_SIGNATURE_PATTERN <- "^TSS[0-9]+$"
TSX_PROJECT_PATTERN <- "^TSP"
TSX_UUID_PATTERN <- "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$"

is_uuid <- function(x) grepl(TSX_UUID_PATTERN, trimws(x))
is_signature_tsx_id <- function(x) grepl(TSX_SIGNATURE_PATTERN, trimws(x), ignore.case = TRUE)
is_project_tsx_id <- function(x) grepl(TSX_PROJECT_PATTERN, trimws(x), ignore.case = TRUE)

resolve_signature_uuid <- function(client, value, call = rlang::caller_env()) {
  value <- trimws(as.character(value))
  if (is_uuid(value)) {
    return(value)
  }
  if (!is_signature_tsx_id(value)) {
    tsx_abort_value(
      paste0(
        encodeString(value, quote = '"'),
        " is neither a TOXsIgN signature id (TSS000123) nor a UUID"
      ),
      call = call
    )
  }
  key <- paste0("sig:", toupper(value))
  if (is.null(client$.ids[[key]])) {
    client$.ids[[key]] <- as.character(tsx_get_json(client, paste0("/signatures/", value))$id)
  }
  client$.ids[[key]]
}

resolve_project_uuid <- function(client, value, call = rlang::caller_env()) {
  value <- trimws(as.character(value))
  if (is_uuid(value)) {
    return(value)
  }
  if (!is_project_tsx_id(value)) {
    tsx_abort_value(
      paste0(
        encodeString(value, quote = '"'),
        " is neither a TOXsIgN project id (TSP000123) nor a UUID"
      ),
      call = call
    )
  }
  key <- paste0("proj:", toupper(value))
  if (is.null(client$.ids[[key]])) {
    client$.ids[[key]] <- as.character(tsx_get_json(client, paste0("/projects/", value))$id)
  }
  client$.ids[[key]]
}

# For the two endpoints that genuinely cannot take a UUID. There is no reverse
# lookup - `q` does not search ids - so the best we can do is fail usefully.
require_signature_tsx_id <- function(value, call = rlang::caller_env()) {
  value <- trimws(as.character(value))
  if (is_signature_tsx_id(value)) {
    return(value)
  }
  if (is_uuid(value)) {
    tsx_abort_value(
      c(
        paste0("tsx_signature() only accepts a TOXsIgN id (TSS000123), not a UUID."),
        "i" = "There is no reverse lookup; find the tsx_id with tsx_search_signatures().",
        "i" = "The sub-resource functions (tsx_signature_entities() etc.) do take UUIDs."
      ),
      call = call
    )
  }
  tsx_abort_value(
    paste0(encodeString(value, quote = '"'), " is not a TOXsIgN signature id (expected TSS000123)"),
    call = call
  )
}

require_project_tsx_id <- function(value, call = rlang::caller_env()) {
  value <- trimws(as.character(value))
  if (is_project_tsx_id(value)) {
    return(value)
  }
  if (is_uuid(value)) {
    tsx_abort_value(
      c(
        "tsx_project() only accepts a TOXsIgN id (TSP000123), not a UUID.",
        "i" = "Find it with tsx_search_projects()."
      ),
      call = call
    )
  }
  tsx_abort_value(
    paste0(encodeString(value, quote = '"'), " is not a TOXsIgN project id (expected TSP000123)"),
    call = call
  )
}
