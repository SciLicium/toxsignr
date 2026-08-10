# 250 signatures served out of a page-based envelope.
sig_pager <- function() {
  function(req) {
    query <- httr2::url_parse(req$url)$query
    page <- as.integer(query$page %||% 1L)
    size <- as.integer(query$page_size %||% 100L)
    total <- 250L
    start <- (page - 1L) * size
    idx <- seq_len(min(size, max(0L, total - start))) + start
    items <- lapply(idx, function(i) signature_record(paste0("TSS", i), paste0("uuid-", i)))
    json_response(page_payload(items, total, page, size))
  }
}

test_that("the default limit makes one request", {
  client <- test_client()
  calls <- 0L
  mock <- function(req) {
    calls <<- calls + 1L
    sig_pager()(req)
  }
  out <- httr2::with_mocked_responses(mock, tsx_search_signatures(client = client, progress = FALSE))
  expect_equal(nrow(out), 100L)
  expect_equal(calls, 1L)
})

test_that("a limit below one page shrinks the request", {
  client <- test_client()
  sizes <- integer(0)
  mock <- function(req) {
    sizes <<- c(sizes, as.integer(httr2::url_parse(req$url)$query$page_size))
    sig_pager()(req)
  }
  out <- httr2::with_mocked_responses(
    mock, tsx_search_signatures(limit = 7L, client = client, progress = FALSE)
  )
  expect_equal(nrow(out), 7L)
  expect_equal(sizes[1], 7L)
})

test_that("limit = NULL fetches everything, without duplicates", {
  client <- test_client()
  out <- suppressWarnings(httr2::with_mocked_responses(
    sig_pager(), tsx_search_signatures(limit = NULL, client = client, progress = FALSE)
  ))
  expect_equal(nrow(out), 250L)
  expect_false(anyDuplicated(out$tsx_id) > 0)
})

test_that("spanning pages forces a stable sort and says why", {
  # Without ORDER BY, OFFSET/LIMIT can repeat or skip rows.
  client <- test_client()
  orders <- character(0)
  mock <- function(req) {
    orders <<- c(orders, httr2::url_parse(req$url)$query$order_by %||% NA_character_)
    sig_pager()(req)
  }
  expect_warning(
    httr2::with_mocked_responses(
      mock, tsx_search_signatures(limit = NULL, client = client, progress = FALSE)
    ),
    class = "toxsign_unstable_pagination"
  )
  expect_true(all(orders == "recent"))
})

test_that("an explicit order_by is left alone", {
  client <- test_client()
  orders <- character(0)
  mock <- function(req) {
    orders <<- c(orders, httr2::url_parse(req$url)$query$order_by %||% NA_character_)
    sig_pager()(req)
  }
  httr2::with_mocked_responses(
    mock, tsx_search_signatures(limit = NULL, order_by = "name", client = client, progress = FALSE)
  )
  expect_true(all(orders == "name"))
})

test_that("a single page does not warn", {
  client <- test_client()
  mock <- function(req) json_response(page_payload(list(signature_record()), 1L))
  expect_no_warning(
    httr2::with_mocked_responses(
      mock, tsx_search_signatures(limit = NULL, client = client, progress = FALSE)
    )
  )
})

test_that("the guard rail fires on a huge result and says how to proceed", {
  client <- test_client()
  mock <- function(req) json_response(page_payload(list(signature_record()), 637604L))
  err <- tryCatch(
    httr2::with_mocked_responses(
      mock, tsx_search_signatures(limit = NULL, client = client, progress = FALSE)
    ),
    error = function(e) e
  )
  expect_s3_class(err, "toxsign_too_many_results")
  expect_match(conditionMessage(err), "637,604")
  expect_match(conditionMessage(err), "max_records = 637604")
})

test_that("an explicit limit bypasses the guard rail", {
  client <- test_client()
  out <- suppressWarnings(httr2::with_mocked_responses(
    sig_pager(), tsx_search_signatures(limit = 120L, client = client, progress = FALSE)
  ))
  expect_equal(nrow(out), 120L)
})

test_that("the guard rail can be raised", {
  client <- test_client()
  out <- suppressWarnings(httr2::with_mocked_responses(
    sig_pager(),
    tsx_search_signatures(limit = NULL, max_records = 1000L, client = client, progress = FALSE)
  ))
  expect_equal(nrow(out), 250L)
})

test_that("page_size above the ceiling is clamped, with a warning", {
  client <- test_client()
  expect_warning(
    httr2::with_mocked_responses(
      sig_pager(),
      tsx_search_signatures(page_size = 500L, limit = 10L, client = client, progress = FALSE)
    ),
    class = "toxsign_clamped"
  )
})

test_that("by-gene deduplicates when no sort order exists", {
  # /by-gene has no order_by, so the same row can arrive on two pages.
  client <- test_client()
  mock <- function(req) {
    page <- as.integer(httr2::url_parse(req$url)$query$page %||% 1L)
    items <- if (page == 1L) {
      list(signature_record("TSS1", "uuid-1"), signature_record("TSS2", "uuid-2"))
    } else {
      list(signature_record("TSS2", "uuid-2"))
    }
    json_response(page_payload(items, 4L, page, 2L))
  }
  out <- expect_warning(
    httr2::with_mocked_responses(
      mock, tsx_signatures_by_gene(entrez_id = 7157, limit = NULL, client = client)
    ),
    class = "toxsign_unstable_pagination"
  )
  expect_false(anyDuplicated(out$id) > 0)
})

test_that("the offset envelope pages", {
  client <- test_client()
  calls <- 0L
  mock <- function(req) {
    calls <<- calls + 1L
    query <- httr2::url_parse(req$url)$query
    offset <- as.integer(query$offset %||% 0L)
    limit <- as.integer(query$limit %||% 200L)
    total <- 300L
    idx <- seq_len(min(limit, max(0L, total - offset))) + offset
    items <- lapply(idx, function(i) list(id = paste0("g", i), entrez_id = i, symbol = paste0("G", i)))
    json_response(list(total = total, items = items))
  }
  out <- httr2::with_mocked_responses(mock, tsx_genes(limit = NULL, client = client))
  expect_equal(nrow(out), 300L)
  expect_equal(calls, 2L)
})

test_that("ontology warns when it hits its ceiling", {
  # No offset on this endpoint, so a full page means "possibly more".
  client <- test_client()
  rows <- lapply(1:50, function(i) list(id = paste0("o", i), onto_id = paste0("X:", i), name = "t"))
  expect_warning(
    httr2::with_mocked_responses(
      function(req) json_response(rows),
      tsx_ontology("species", limit = 50L, client = client)
    ),
    class = "toxsign_truncated"
  )
})
