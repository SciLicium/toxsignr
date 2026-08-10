#' HTTP plumbing: headers, timeouts, retries, error mapping
#'
#' @keywords internal
#' @name toxsignr-request
NULL

# Read timeout by workload. The expensive ones are expensive server-side: the
# similarity queries raise work_mem and the ZIP is assembled entirely in RAM.
TSX_READ_TIMEOUTS <- c(
  default = 60,
  heavy = 180, # compare, compare-matrix, chempsy/prediction
  download = 300,
  aop = 120 # one outbound AOP-Wiki call per link, server-side
)

tsx_user_agent <- function() {
  paste0(
    "toxsign-r/", as.character(utils::packageVersion("toxsignr")),
    " (httr2/", as.character(utils::packageVersion("httr2")),
    "; R/", getRversion(), "; ", R.version$platform, ")"
  )
}

build_request <- function(client, path, profile = "default") {
  req <- httr2::request(paste0(client$api_root, path))
  req <- httr2::req_user_agent(req, tsx_user_agent())
  req <- httr2::req_headers(
    req,
    Accept = "application/json",
    # Echoed in errors so a failure can be matched against the server's logs.
    `X-Toxsign-Client-Request-Id` = uuid_like()
  )
  token <- client$.secret$token
  if (!is.null(token)) {
    req <- httr2::req_headers(req, Authorization = paste("Bearer", token), .redact = "Authorization")
  }
  req <- httr2::req_timeout(req, unname(TSX_READ_TIMEOUTS[[profile]]))

  # Read timeouts on the expensive endpoints are NOT retried: the server has
  # already paid for the work and a retry only multiplies the load.
  retryable <- if (identical(profile, "default")) {
    function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
  } else {
    function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
  }

  req <- httr2::req_retry(
    req,
    max_tries = client$max_tries,
    is_transient = retryable,
    # Exponential with full jitter, capped at 30s; Retry-After wins when present.
    backoff = function(i) min(30, stats::runif(1, 0, 0.5 * 2^i))
  )
  # We map statuses to typed conditions ourselves.
  httr2::req_error(req, is_error = function(resp) FALSE)
}

perform <- function(client, req, path, method, profile, call = rlang::caller_env()) {
  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_failure = function(cnd) {
      msg <- conditionMessage(cnd)
      if (grepl("timed?.?out|Timeout", msg, ignore.case = TRUE)) {
        if (!identical(profile, "default")) {
          tsx_abort(
            c(
              paste0(method, " ", path, " timed out after ", TSX_READ_TIMEOUTS[[profile]], "s."),
              "i" = paste(
                "This endpoint is expensive server-side and is not retried",
                "automatically - narrow the query (lower top_n, add species_id)."
              )
            ),
            "toxsign_timeout",
            call = call
          )
        }
        tsx_abort(paste0(method, " ", path, " timed out"), "toxsign_timeout", call = call)
      }
      tsx_abort(
        c(paste0("could not reach ", client$base_url), "x" = msg),
        "toxsign_connection",
        call = call
      )
    }
  )

  if (httr2::resp_status(resp) >= 400) {
    handle_error_response(resp, paste0(client$api_root, path), method, call = call)
  }
  resp
}

tsx_get_json <- function(client, path, query = list(), profile = "default",
                         call = rlang::caller_env()) {
  req <- build_request(client, path, profile)
  req <- httr2::req_url_query(req, !!!drop_null(query))
  resp <- perform(client, req, path, "GET", profile, call = call)
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

tsx_post_json <- function(client, path, body = list(), profile = "default",
                          call = rlang::caller_env()) {
  req <- build_request(client, path, profile)
  # auto_unbox = TRUE would turn a one-gene list into a bare string and the API
  # would 422; the explicit unbox list is what keeps `up = "TP53"` a JSON array.
  req <- httr2::req_body_raw(
    req,
    jsonlite::toJSON(drop_null(body), auto_unbox = FALSE, null = "null", digits = NA),
    type = "application/json"
  )
  resp <- perform(client, req, path, "POST", profile, call = call)
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

tsx_get_raw <- function(client, path, profile = "download", call = rlang::caller_env()) {
  req <- build_request(client, path, profile)
  req <- httr2::req_headers(req, Accept = "application/zip")
  resp <- perform(client, req, path, "GET", profile, call = call)
  httr2::resp_body_raw(resp)
}

# Scalars that must stay scalars in the JSON body, even when length 1.
unbox_scalars <- function(body, names) {
  for (nm in names) {
    if (!is.null(body[[nm]])) body[[nm]] <- jsonlite::unbox(body[[nm]])
  }
  body
}

drop_null <- function(x) x[!vapply(x, is.null, logical(1))]

uuid_like <- function() {
  hex <- paste(sample(c(0:9, letters[1:6]), 32, replace = TRUE), collapse = "")
  paste(
    substr(hex, 1, 8), substr(hex, 9, 12), substr(hex, 13, 16),
    substr(hex, 17, 20), substr(hex, 21, 32),
    sep = "-"
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x
