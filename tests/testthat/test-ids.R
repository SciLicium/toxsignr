# The tsx_id / UUID split is the API's biggest trap; these lock in that the
# package absorbs it so users never meet it.

UUID <- "11111111-1111-1111-1111-111111111111"

test_that("sub-resources accept a tsx_id and resolve it", {
  client <- test_client()
  seen <- character(0)
  mock <- function(req) {
    seen <<- c(seen, req$url)
    if (grepl("/entities", req$url)) {
      json_response(list(items = list(), total = 0L, regulation = "UP"))
    } else {
      json_response(signature_record("TSS463956", UUID))
    }
  }
  httr2::with_mocked_responses(mock, tsx_signature_entities("TSS463956", client = client))
  expect_true(any(grepl("/signatures/TSS463956$", seen)))
  expect_true(any(grepl(paste0("/signatures/", UUID, "/entities"), seen)))
})

test_that("sub-resources accept a UUID without a lookup", {
  client <- test_client()
  seen <- character(0)
  mock <- function(req) {
    seen <<- c(seen, req$url)
    json_response(list(items = list(), total = 0L, regulation = "UP"))
  }
  httr2::with_mocked_responses(mock, tsx_signature_entities(UUID, client = client))
  expect_length(seen, 1L)
})

test_that("resolution is memoised per client", {
  client <- test_client()
  lookups <- 0L
  mock <- function(req) {
    if (grepl("/signatures/TSS1$", req$url)) {
      lookups <<- lookups + 1L
      return(json_response(signature_record("TSS1", UUID)))
    }
    json_response(list(items = list(), total = 0L, regulation = "UP"))
  }
  httr2::with_mocked_responses(mock, {
    tsx_signature_entities("TSS1", client = client)
    tsx_signature_entities("TSS1", "DOWN", client = client)
  })
  expect_equal(lookups, 1L)
})

test_that("the detail endpoint rejects a UUID with a way forward", {
  # There is no reverse lookup, so the error has to be actionable.
  err <- tryCatch(tsx_signature(UUID, client = test_client()), error = function(e) e)
  expect_s3_class(err, "toxsign_value")
  expect_match(conditionMessage(err), "no reverse lookup")
})

test_that("nonsense identifiers are rejected", {
  client <- test_client()
  expect_error(tsx_signature("banana", client = client), class = "toxsign_value")
  expect_error(tsx_signature_entities("banana", client = client), class = "toxsign_value")
  expect_error(tsx_project(UUID, client = client), class = "toxsign_value")
})

test_that("lowercase tsx ids work", {
  client <- test_client()
  mock <- function(req) {
    if (grepl("/entities", req$url)) {
      json_response(list(items = list(), total = 0L, regulation = "UP"))
    } else {
      json_response(signature_record("TSS1", UUID))
    }
  }
  expect_no_error(
    httr2::with_mocked_responses(mock, tsx_signature_entities("tss1", client = client))
  )
})

test_that("project sub-resources resolve too", {
  client <- test_client()
  seen <- character(0)
  mock <- function(req) {
    seen <<- c(seen, req$url)
    if (grepl("/assays", req$url)) {
      json_response(list())
    } else {
      json_response(list(id = "proj-uuid", tsx_id = "TSP31178"))
    }
  }
  httr2::with_mocked_responses(mock, tsx_project_assays("TSP31178", client = client))
  expect_true(any(grepl("/projects/proj-uuid/assays", seen)))
})
