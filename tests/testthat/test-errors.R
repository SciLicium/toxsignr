test_that("statuses map to classed conditions", {
  client <- test_client()
  cases <- list(
    "400" = "toxsign_bad_request", "401" = "toxsign_auth", "403" = "toxsign_forbidden",
    "404" = "toxsign_not_found", "422" = "toxsign_validation", "500" = "toxsign_server"
  )
  for (status in names(cases)) {
    expect_error(
      httr2::with_mocked_responses(
        function(req) json_response(list(detail = "nope"), status = as.integer(status)),
        tsx_signature_facets(client)
      ),
      class = cases[[status]]
    )
  }
})

test_that("a 404 says it might mean 'private', not 'absent'", {
  client <- test_client()
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) json_response(list(detail = "Signature not found"), status = 404L),
      tsx_signature("TSS1", client = client)
    ),
    error = function(e) e
  )
  expect_match(conditionMessage(err), "not public and not visible")
})

test_that("Pydantic validation detail is readable", {
  client <- test_client()
  detail <- list(list(
    loc = list("query", "page_size"),
    msg = "Input should be less than or equal to 100",
    type = "less_than_equal"
  ))
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) json_response(list(detail = detail), status = 422L),
      tsx_signature_facets(client)
    ),
    error = function(e) e
  )
  expect_match(conditionMessage(err), "page_size: Input should be less")
})

test_that("a non-JSON body points at base_url", {
  client <- test_client()
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) {
        httr2::response(status_code = 502L, body = charToRaw("<html>Bad Gateway</html>"),
                        headers = list(`Content-Type` = "text/html"))
      },
      tsx_signature_facets(client)
    ),
    error = function(e) e
  )
  expect_match(conditionMessage(err), "is base_url right")
})

test_that("errors carry the toxsign_error parent class", {
  client <- test_client()
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) json_response(list(detail = "x"), status = 404L),
      tsx_signature_facets(client)
    ),
    error = function(e) e
  )
  expect_s3_class(err, "toxsign_error")
})

# ── authentication reasons ──

auth_response <- function(code = NULL, detail = "nope") {
  headers <- if (is.null(code)) {
    list(`WWW-Authenticate` = "Bearer", `Content-Type` = "application/json")
  } else {
    list(
      `WWW-Authenticate` = paste0('Bearer error="', code, '"'),
      `Content-Type` = "application/json"
    )
  }
  httr2::response(
    status_code = 401L,
    headers = headers,
    body = charToRaw(jsonlite::toJSON(list(detail = detail), auto_unbox = TRUE))
  )
}

test_that("a retired key gets its own condition class", {
  # A rotated server pepper is not something the user can fix by retyping.
  client <- test_client(token = "tsx_abc")
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) auth_response("key_retired"),
      tsx_whoami(client)
    ),
    error = function(e) e
  )
  expect_s3_class(err, "toxsign_key_retired")
  # Still an auth error, so existing handlers keep working.
  expect_s3_class(err, "toxsign_auth")
  expect_s3_class(err, "toxsign_error")
  expect_equal(err$auth_code, "key_retired")
})

test_that("an ordinary bad key is not reported as retired", {
  client <- test_client(token = "tsx_abc")
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) auth_response("invalid_token"),
      tsx_whoami(client)
    ),
    error = function(e) e
  )
  expect_s3_class(err, "toxsign_auth")
  expect_false(inherits(err, "toxsign_key_retired"))
  expect_equal(err$auth_code, "invalid_token")
})

test_that("other reasons are exposed on the condition", {
  client <- test_client(token = "tsx_abc")
  for (code in c("malformed_key", "key_revoked", "key_expired", "account_disabled")) {
    err <- tryCatch(
      httr2::with_mocked_responses(function(req) auth_response(code), tsx_whoami(client)),
      error = function(e) e
    )
    expect_equal(err$auth_code, code, info = code)
    expect_false(inherits(err, "toxsign_key_retired"))
  }
})

test_that("a bare Bearer header degrades gracefully", {
  # Older servers send no code; that must still be a plain auth error.
  client <- test_client(token = "tsx_abc")
  err <- tryCatch(
    httr2::with_mocked_responses(function(req) auth_response(NULL), tsx_whoami(client)),
    error = function(e) e
  )
  expect_s3_class(err, "toxsign_auth")
  expect_equal(err$auth_code, "")
})

test_that("a retired key can be handled on its own", {
  client <- test_client(token = "tsx_abc")
  handled <- tryCatch(
    httr2::with_mocked_responses(
      function(req) auth_response("key_retired"),
      tsx_whoami(client)
    ),
    toxsign_key_retired = function(e) "regenerate"
  )
  expect_equal(handled, "regenerate")
})
