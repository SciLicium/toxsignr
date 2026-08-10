# Builders for mocked payloads, mirroring the real API shapes.

BASE_URL <- "http://testserver"

test_client <- function(token = NULL, max_tries = 1L, ...) {
  withr::local_envvar(c(
    TOXSIGN_API_KEY = NA, TOXSIGN_BASE_URL = NA,
    TOXSIGN_PROFILE = NA, TOXSIGN_MAX_RECORDS = NA
  ), .local_envir = parent.frame())
  tsx_client(base_url = BASE_URL, token = token, max_tries = max_tries, ...)
}

json_response <- function(body, status = 200L, url = paste0(BASE_URL, "/api/v1/x")) {
  httr2::response_json(status_code = status, body = body, url = url)
}

# Serve a sequence of responses across successive requests.
mock_sequence <- function(responses) {
  i <- 0L
  function(req) {
    i <<- i + 1L
    responses[[min(i, length(responses))]]
  }
}

page_payload <- function(items, total, page = 1L, page_size = 100L) {
  list(total = total, page = page, page_size = page_size, items = items)
}

signature_record <- function(tsx_id = "TSS1",
                             uuid = "11111111-1111-1111-1111-111111111111",
                             ...) {
  utils::modifyList(
    list(
      id = uuid, tsx_id = tsx_id, name = "a signature",
      signature_type = "TRANSCRIPTOMICS", identifier_type = "ENTREZ",
      exp_type = "INVITRO", pvalue = 0.05, cutoff = 1,
      up_entity_number = 3L, down_entity_number = 2L,
      interrogated_entity_number = 100L, has_expression = TRUE,
      factor_id = "f-1", created_at = "2026-01-01T00:00:00Z",
      chemical_names = list()
    ),
    list(...)
  )
}

compare_payload <- function(results = NULL, unresolved = list(), capped = FALSE,
                            resolved_up = 3L, resolved_down = 2L) {
  list(
    query = list(
      resolved_up = resolved_up, resolved_down = resolved_down,
      unresolved = unresolved, method = "overlap",
      candidates_scored = if (capped) 1000L else 12L,
      capped = capped, cross_species = FALSE
    ),
    results = results %||% list(list(
      signature_id = "22222222-2222-2222-2222-222222222222",
      tsx_id = "TSS9", name = "hit", signature_type = "TRANSCRIPTOMICS",
      species_name = "Homo sapiens", tissue_name = "liver",
      chemical_names = list("doxorubicin", "cisplatin"), project_id = "p-1",
      up_up = 3L, down_down = 1L, concordant = 4L, discordant = 0L,
      jaccard = 0.2, score = 0.9, pvalue = 1e-5,
      up_entity_number = 20L, down_entity_number = 10L
    ))
  )
}

make_zip <- function(members) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  paths <- character(0)
  for (name in names(members)) {
    path <- file.path(dir, name)
    writeLines(members[[name]], path)
    paths <- c(paths, path)
  }
  zip_path <- file.path(dir, "archive.zip")
  if (length(paths)) {
    utils::zip(zip_path, paths, flags = "-j9Xq")
  } else {
    # An archive with no members is a valid response from this endpoint.
    empty <- file.path(dir, ".keep")
    file.create(empty)
    utils::zip(zip_path, empty, flags = "-j9Xq")
    zip_path <- zip_path
  }
  readBin(zip_path, "raw", file.info(zip_path)$size)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
