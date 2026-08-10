#' Conditions raised by toxsignr
#'
#' Every error and warning carries a class, so you can handle exactly the ones
#' you care about:
#'
#' ```r
#' tryCatch(tsx_signature("TSS1"), toxsign_not_found = function(e) NULL)
#'
#' withCallingHandlers(
#'   tsx_compare(deg = deg),
#'   toxsign_capped_results = function(w) stop("need an exhaustive ranking")
#' )
#' ```
#'
#' `toxsign_key_retired` deserves its own handler: it means the server's API
#' key pepper changed, so every key issued before it is dead. Nothing the user
#' can do to the token helps - retrying, re-copying and re-typing all fail
#' identically. It inherits `toxsign_auth`, so existing handlers still catch it.
#'
#' Errors: `toxsign_bad_request`, `toxsign_auth`, `toxsign_key_retired`,
#' `toxsign_forbidden`,
#' `toxsign_not_found`, `toxsign_conflict`, `toxsign_validation`,
#' `toxsign_rate_limited`, `toxsign_server`, `toxsign_timeout`,
#' `toxsign_connection`, `toxsign_value`, `toxsign_config`,
#' `toxsign_too_many_results` - all inheriting `toxsign_error`.
#'
#' Warnings: `toxsign_unresolved_genes`, `toxsign_capped_results`,
#' `toxsign_empty_query`, `toxsign_truncated`, `toxsign_unfiltered`,
#' `toxsign_unstable_pagination`, `toxsign_empty_archive`, `toxsign_clamped`,
#' `toxsign_insecure_config` - all inheriting `toxsign_warning`.
#'
#' @name toxsign-conditions
NULL

tsx_abort <- function(message, class, ..., call = rlang::caller_env()) {
  rlang::abort(
    message,
    class = c(class, "toxsign_error"),
    ...,
    call = call
  )
}

tsx_warn <- function(message, class, ..., call = rlang::caller_env()) {
  rlang::warn(message, class = c(class, "toxsign_warning"), ..., call = call)
}

tsx_abort_value <- function(message, call = rlang::caller_env()) {
  tsx_abort(message, "toxsign_value", call = call)
}

tsx_abort_config <- function(message, call = rlang::caller_env()) {
  tsx_abort(message, "toxsign_config", call = call)
}

# The reason the server gives in WWW-Authenticate (RFC 6750). A header code
# rather than the prose message: the message can be reworded at any time, and a
# client keying off it would stop recognising the case in silence.
auth_code <- function(resp) {
  header <- tryCatch(httr2::resp_header(resp, "WWW-Authenticate"), error = function(e) NULL)
  if (is.null(header)) {
    return("")
  }
  match <- regmatches(header, regexec('error\\s*=\\s*"?([A-Za-z0-9_-]+)"?', header))[[1]]
  if (length(match) < 2) "" else match[2]
}

# Codes that get their own condition class on top of toxsign_auth.
AUTH_CODE_CLASSES <- c(key_retired = "toxsign_key_retired")

status_class <- function(status) {
  switch(as.character(status),
    "400" = "toxsign_bad_request",
    "401" = "toxsign_auth",
    "403" = "toxsign_forbidden",
    "404" = "toxsign_not_found",
    "409" = "toxsign_conflict",
    "422" = "toxsign_validation",
    "429" = "toxsign_rate_limited",
    if (status >= 500) "toxsign_server" else "toxsign_api"
  )
}

# The API answers errors in three shapes: a string detail, Pydantic's list of
# {loc, msg, type}, and non-JSON (usually a proxy's HTML page, which nearly
# always means the base URL is wrong).
extract_detail <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)

  if (is.null(body)) {
    text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    text <- trimws(substr(text, 1, 200))
    return(paste0(
      "non-JSON response from the server (is base_url right?): ", text
    ))
  }

  detail <- body$detail
  if (is.null(detail)) {
    return(substr(jsonlite::toJSON(body, auto_unbox = TRUE), 1, 200))
  }
  if (is.character(detail) && length(detail) == 1) {
    return(detail)
  }
  if (is.list(detail)) {
    parts <- vapply(detail, function(item) {
      loc <- setdiff(unlist(item$loc %||% list()), c("body", "query"))
      msg <- item$msg %||% ""
      if (length(loc)) paste0(paste(loc, collapse = "."), ": ", msg) else as.character(msg)
    }, character(1))
    return(paste(parts, collapse = "; "))
  }
  as.character(detail)
}

handle_error_response <- function(resp, req_url, method, call = rlang::caller_env()) {
  status <- httr2::resp_status(resp)
  detail <- extract_detail(resp)
  class <- status_class(status)
  code <- ""

  if (identical(class, "toxsign_auth")) {
    code <- auth_code(resp)
    # `[[` on a named vector errors when the name is absent, so test membership.
    if (code %in% names(AUTH_CODE_CLASSES)) {
      class <- c(unname(AUTH_CODE_CLASSES[[code]]), class)
    }
  }

  if (identical(class, "toxsign_not_found")) {
    detail <- paste0(
      detail,
      " - not found, or it exists but is not public and not visible with ",
      "the current token (check tsx_whoami())"
    )
  }

  tsx_abort(
    c(
      paste0(method, " ", req_url, " -> ", status),
      "x" = detail
    ),
    class,
    status = status,
    url = req_url,
    auth_code = code,
    call = call
  )
}
