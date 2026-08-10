test_that("numeric ids never go out in scientific notation", {
  # 1e+05 would be sent as a symbol and bounce straight back as unresolved.
  expect_equal(as_gene_tokens(c(100000, 100000, 1e5)), "100000")
  expect_equal(as_gene_tokens(c(7157L, 4609L)), c("7157", "4609"))
})

test_that("tokens deduplicate and drop blanks", {
  expect_equal(
    as_gene_tokens(c("TP53", "TP53", "", NA, "  MYC  ", "NA")),
    c("TP53", "MYC")
  )
})

test_that("gene column detection ignores case and separators", {
  for (col in c("symbol", "gene_symbol", "Gene.Symbol", "entrez_id", "GENE")) {
    deg <- data.frame(x = c("A", "B"), log2fc = c(1, -1))
    names(deg)[1] <- col
    expect_equal(split_deg_table(deg), list(up = "A", down = "B"), info = col)
  }
})

test_that("direction comes from any common log2FC column", {
  for (col in c("log2fc", "log2FoldChange", "logFC", "lfc")) {
    deg <- data.frame(symbol = c("A", "B"), x = c(2, -2))
    names(deg)[2] <- col
    expect_equal(split_deg_table(deg), list(up = "A", down = "B"), info = col)
  }
})

test_that("an explicit direction column is honoured", {
  for (values in list(c("up", "down"), c("UP", "DOWN"), c(1, -1), c("+", "-"))) {
    deg <- data.frame(symbol = c("A", "B"), direction = values)
    expect_equal(split_deg_table(deg), list(up = "A", down = "B"))
  }
})

test_that("lfc_threshold drops the middle", {
  deg <- data.frame(symbol = c("A", "B", "C"), log2fc = c(2, 0.3, -2))
  expect_equal(split_deg_table(deg, lfc_threshold = 1), list(up = "A", down = "C"))
})

test_that("a missing gene column names what was seen and what was wanted", {
  deg <- data.frame(probe = "x", log2fc = 1)
  expect_error(split_deg_table(deg), class = "toxsign_value")
  err <- tryCatch(split_deg_table(deg), error = function(e) conditionMessage(e))
  expect_match(err, "probe")     # what we found
  expect_match(err, "symbol")    # what we wanted
  expect_match(err, "gene_col")  # how to fix it
})

test_that("a missing direction is an error, not a guess", {
  deg <- data.frame(symbol = "A", baseMean = 10)
  expect_error(split_deg_table(deg), "direction of regulation", class = "toxsign_value")
})

test_that("unusable direction values are rejected", {
  deg <- data.frame(symbol = c("A", "B"), direction = c("yes", "maybe"))
  expect_error(split_deg_table(deg), "no recognisable direction", class = "toxsign_value")
})

test_that("a significance column warns that we do not filter", {
  deg <- data.frame(symbol = "A", log2fc = 2, padj = 0.9)
  expect_warning(split_deg_table(deg), class = "toxsign_unfiltered")
})

test_that("a delimited file is read and split", {
  path <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("symbol\tlog2FoldChange", "TP53\t2.5", "CCNB1\t-3.1"), path)
  expect_equal(split_deg_table(read_deg_table(path)), list(up = "TP53", down = "CCNB1"))
})

test_that("gene lists serialise as JSON arrays, even at length 1", {
  # as.list() here would produce [["TP53"]] and the API would 422.
  body <- list(up = "TP53", down = character(0))
  json <- as.character(jsonlite::toJSON(body, auto_unbox = FALSE))
  expect_match(json, '"up":\\["TP53"\\]')
})

test_that("signature and gene lists are mutually exclusive, before any request", {
  client <- test_client()
  expect_error(
    tsx_compare(signature = "TSS1", up = "TP53", client = client),
    "not both", class = "toxsign_value"
  )
})

test_that("no input fails before any request", {
  expect_error(tsx_compare(client = test_client()), "No gene identifiers", class = "toxsign_value")
})

test_that("compare returns a tibble carrying its query summary", {
  client <- test_client()
  hits <- httr2::with_mocked_responses(
    function(req) json_response(compare_payload()),
    tsx_compare(up = c("TP53", "MYC"), top_n = 50L, client = client)
  )
  expect_s3_class(hits, "toxsign_compare")
  expect_equal(hits$tsx_id, "TSS9")
  expect_equal(hits$chemical, "doxorubicin; cisplatin")
  expect_type(hits$chemical_names, "list")
  expect_false(tsx_query_summary(hits)$capped)
})

test_that("server ordering is preserved", {
  client <- test_client()
  base <- compare_payload()$results[[1]]
  results <- lapply(c("TSS_A", "TSS_B", "TSS_C"), function(id) {
    utils::modifyList(base, list(tsx_id = id))
  })
  hits <- httr2::with_mocked_responses(
    function(req) json_response(compare_payload(results = results)),
    tsx_compare(up = "TP53", top_n = 50L, client = client)
  )
  expect_equal(hits$tsx_id, c("TSS_A", "TSS_B", "TSS_C"))
})

test_that("unresolved genes warn by default", {
  client <- test_client()
  expect_warning(
    httr2::with_mocked_responses(
      function(req) json_response(compare_payload(unresolved = list("NOPE1", "NOPE2"))),
      tsx_compare(up = "TP53", top_n = 50L, client = client)
    ),
    class = "toxsign_unresolved_genes"
  )
})

test_that("unresolved genes can be made fatal or silent", {
  client <- test_client()
  mock <- function(req) json_response(compare_payload(unresolved = list("NOPE")))

  expect_error(
    httr2::with_mocked_responses(mock, tsx_compare(up = "TP53", on_unresolved = "error", client = client)),
    class = "toxsign_value"
  )
  expect_no_warning(
    httr2::with_mocked_responses(
      mock,
      tsx_compare(up = "TP53", top_n = 50L, on_unresolved = "ignore", client = client)
    )
  )
})

test_that("a capped ranking always warns", {
  # Fires on nearly every real query; silence would misrepresent the ranking.
  client <- test_client()
  expect_warning(
    httr2::with_mocked_responses(
      function(req) json_response(compare_payload(capped = TRUE)),
      tsx_compare(up = "TP53", top_n = 50L, client = client)
    ),
    class = "toxsign_capped_results"
  )
})

test_that("nothing resolved warns and returns a typed empty tibble", {
  client <- test_client()
  hits <- suppressWarnings(httr2::with_mocked_responses(
    function(req) json_response(compare_payload(results = list(), resolved_up = 0L, resolved_down = 0L)),
    tsx_compare(up = "NOPE", client = client)
  ))
  expect_equal(nrow(hits), 0L)
  expect_true("score" %in% names(hits))  # schema stable even when empty
})

test_that("tsx_query_summary explains itself when the attribute is gone", {
  expect_error(tsx_query_summary(tibble::tibble(a = 1)), class = "toxsign_value")
})
