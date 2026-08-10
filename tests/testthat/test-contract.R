# Contract drift guard.
#
# This package lives in its own repository, so nothing forces it to move when
# the API does. The offline half checks that tsx_limits still agrees with the
# pinned schema snapshot — where a stale constant shows up first. The live half
# runs nightly.

snapshot <- function() {
  path <- testthat::test_path("openapi_subset.json")
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

test_that("the snapshot parses", {
  snap <- snapshot()
  expect_gt(length(snap$paths), 20L)
  expect_gt(length(snap$schemas), 10L)
})

test_that("client ceilings match the pinned schema", {
  # A ceiling drifting apart from tsx_limits means we clamp to the wrong value.
  snap <- snapshot()
  cases <- list(
    list("/api/v1/signatures", "get", "page_size", tsx_limits$page_size_max),
    list("/api/v1/signatures/by-gene", "get", "page_size", tsx_limits$page_size_max),
    list("/api/v1/projects", "get", "page_size", tsx_limits$page_size_max),
    list("/api/v1/genes", "get", "limit", tsx_limits$biology_limit_max),
    list("/api/v1/proteins", "get", "limit", tsx_limits$biology_limit_max),
    list("/api/v1/metabolites", "get", "limit", tsx_limits$biology_limit_max),
    list("/api/v1/ontologies/{onto_type}", "get", "limit", tsx_limits$ontology_limit_max),
    list("/api/v1/search", "get", "limit", tsx_limits$search_limit_max),
    list("/api/v1/signatures/{signature_id}/entities", "get", "limit", tsx_limits$entities_limit_max),
    list(
      "/api/v1/signatures/{signature_id}/expression", "get", "max_points",
      tsx_limits$expression_max_points_max
    )
  )
  for (case in cases) {
    bounds <- snap$paths[[case[[1]]]][[case[[2]]]]$params[[case[[3]]]]
    expect_equal(
      as.numeric(bounds$maximum), as.numeric(case[[4]]),
      info = paste(case[[1]], case[[3]])
    )
  }
})

test_that("the compare request fields we build by hand are all known", {
  props <- unlist(snapshot()$schemas$SignatureCompareRequest$properties)
  expect_true(all(c(
    "signature_id", "up", "down", "signature_type", "species_id",
    "top_n", "min_overlap", "cross_species"
  ) %in% props))
})

test_that("the compare response fields we read are all known", {
  snap <- snapshot()
  summary <- unlist(snap$schemas$SignatureQuerySummary$properties)
  expect_true(all(c(
    "resolved_up", "resolved_down", "unresolved", "capped", "candidates_scored"
  ) %in% summary))

  result <- unlist(snap$schemas$SignatureCompareResult$properties)
  expect_true(all(c(
    "tsx_id", "signature_id", "score", "pvalue", "concordant", "chemical_names"
  ) %in% result))
})

test_that("the live schema still matches the snapshot", {
  base_url <- Sys.getenv("TOXSIGN_TEST_BASE_URL", "")
  skip_if(!nzchar(base_url), "TOXSIGN_TEST_BASE_URL is not set")

  live <- jsonlite::fromJSON(
    paste0(sub("/+$", "", base_url), "/api/openapi.json"),
    simplifyVector = FALSE
  )
  snap <- snapshot()

  problems <- character(0)
  for (path in names(snap$paths)) {
    if (is.null(live$paths[[path]])) {
      problems <- c(problems, paste("path gone:", path))
      next
    }
    for (method in names(snap$paths[[path]])) {
      op <- live$paths[[path]][[method]]
      if (is.null(op)) {
        problems <- c(problems, paste("method gone:", toupper(method), path))
        next
      }
      live_params <- vapply(op$parameters %||% list(), function(p) p$name, character(1))
      missing <- setdiff(names(snap$paths[[path]][[method]]$params), live_params)
      if (length(missing)) {
        problems <- c(problems, paste0(
          "params gone on ", toupper(method), " ", path, ": ", paste(missing, collapse = ", ")
        ))
      }
    }
  }
  for (name in names(snap$schemas)) {
    live_schema <- live$components$schemas[[name]]
    if (is.null(live_schema)) {
      problems <- c(problems, paste("schema gone:", name))
      next
    }
    missing <- setdiff(unlist(snap$schemas[[name]]$properties), names(live_schema$properties))
    if (length(missing)) {
      problems <- c(problems, paste0(
        "fields gone from ", name, ": ", paste(missing, collapse = ", ")
      ))
    }
  }

  expect_equal(problems, character(0))
})
