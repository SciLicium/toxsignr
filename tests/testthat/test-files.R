ONE_COLUMN <- c("10046", "11000", "1534")            # what live data actually holds
TWO_COLUMN <- c("10046\tCDKN1A", "11000\tPRKD3")
WITH_HEADER <- c("entrez_id\tsymbol", "10046\tCDKN1A")
EXPRESSION <- c("16\tAARS1\t1.21\t0.001\t0.01", "23\tABCF1\t-0.85\t0.02\t0.04")

test_that("one-column entity files parse", {
  out <- parse_entities(ONE_COLUMN)
  expect_equal(out$entrez_id, c(10046L, 11000L, 1534L))
  expect_true(all(is.na(out$symbol)))
  expect_type(out$entrez_id, "integer")
})

test_that("two-column entity files parse", {
  expect_equal(parse_entities(TWO_COLUMN)$symbol, c("CDKN1A", "PRKD3"))
})

test_that("a header row is skipped", {
  out <- parse_entities(WITH_HEADER)
  expect_equal(nrow(out), 1L)
  expect_equal(out$entrez_id, 10046L)
})

test_that("an empty entity file gives a typed empty tibble", {
  out <- parse_entities(character(0))
  expect_equal(nrow(out), 0L)
  expect_equal(names(out), c("entrez_id", "symbol"))
  expect_type(out$entrez_id, "integer")
})

test_that("expression files parse with the right types", {
  out <- parse_expression(EXPRESSION)
  expect_equal(names(out), c("entrez_id", "symbol", "log2fc", "pvalue", "padj"))
  expect_equal(out$log2fc[1], 1.21)
  expect_type(out$padj, "double")
})

test_that("NA and empty symbols become missing", {
  out <- parse_entities(c("1\tNA", "2\t", "3\tTP53"))
  expect_equal(is.na(out$symbol), c(TRUE, TRUE, FALSE))
})

with_download <- function(payload, expr, tsx_id = "TSS1",
                          uuid = "11111111-1111-1111-1111-111111111111") {
  mock <- function(req) {
    if (grepl("/download", req$url)) {
      return(httr2::response(status_code = 200L, body = payload,
                             headers = list(`Content-Type` = "application/zip")))
    }
    json_response(signature_record(tsx_id, uuid))
  }
  httr2::with_mocked_responses(mock, expr)
}

test_that("every member is parsed", {
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(
    up_entities.tsv = ONE_COLUMN, down_entities.tsv = TWO_COLUMN,
    interrogated_entities.tsv = ONE_COLUMN, expression_values.tsv = EXPRESSION
  ))
  files <- with_download(payload, tsx_signature_files("TSS1", client = client))
  expect_setequal(names(files), c("up", "down", "interrogated", "expression"))
  expect_equal(nrow(files$up), 3L)
  expect_equal(nrow(files$expression), 2L)
})

test_that("missing members come back as typed empty tibbles", {
  # A partial archive is normal; callers must not have to check membership.
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(up_entities.tsv = ONE_COLUMN))
  files <- with_download(payload, tsx_signature_files("TSS1", client = client))
  expect_equal(nrow(files$up), 3L)
  expect_equal(nrow(files$down), 0L)
  expect_equal(names(files$down), c("entrez_id", "symbol"))
  expect_equal(names(files$expression), c("entrez_id", "symbol", "log2fc", "pvalue", "padj"))
})

test_that("which limits what is parsed", {
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(up_entities.tsv = ONE_COLUMN, expression_values.tsv = EXPRESSION))
  files <- with_download(payload, tsx_signature_files("TSS1", which = "up", client = client))
  expect_equal(names(files), "up")
})

test_that("a second fetch is served from cache", {
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(up_entities.tsv = ONE_COLUMN))
  downloads <- 0L
  mock <- function(req) {
    if (grepl("/download", req$url)) {
      downloads <<- downloads + 1L
      return(httr2::response(status_code = 200L, body = payload,
                             headers = list(`Content-Type` = "application/zip")))
    }
    json_response(signature_record())
  }
  httr2::with_mocked_responses(mock, {
    tsx_signature_files("TSS1", client = client)
    tsx_signature_files("TSS1", client = client)
  })
  expect_equal(downloads, 1L)
})

test_that("refresh bypasses the cache", {
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(up_entities.tsv = ONE_COLUMN))
  downloads <- 0L
  mock <- function(req) {
    if (grepl("/download", req$url)) {
      downloads <<- downloads + 1L
      return(httr2::response(status_code = 200L, body = payload,
                             headers = list(`Content-Type` = "application/zip")))
    }
    json_response(signature_record())
  }
  httr2::with_mocked_responses(mock, {
    tsx_signature_files("TSS1", client = client)
    tsx_signature_files("TSS1", refresh = TRUE, client = client)
  })
  expect_equal(downloads, 2L)
})

test_that("cache info and clear work", {
  withr::local_envvar(TOXSIGN_CACHE_DIR = withr::local_tempdir())
  client <- test_client()
  payload <- make_zip(list(up_entities.tsv = ONE_COLUMN))
  with_download(payload, tsx_signature_files("TSS1", client = client))
  info <- tsx_cache_info()
  expect_equal(info$tsx_id, "TSS1")
  expect_equal(tsx_cache_clear(), 1L)
  expect_equal(nrow(tsx_cache_info()), 0L)
})
