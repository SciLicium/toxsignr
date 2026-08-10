#' Pagination across the three envelopes, plus the runaway guard
#'
#' The API paginates three different ways, and the page-based endpoints have no
#' guaranteed sort order unless one is requested. Both problems are absorbed
#' here so the resource functions stay readable.
#'
#' @keywords internal
#' @name toxsignr-paginate
NULL

clamp <- function(value, ceiling, name, call = rlang::caller_env()) {
  value <- as.integer(value)
  if (value > ceiling) {
    tsx_warn(
      paste0(name, " = ", value, " exceeds the server maximum of ", ceiling, "; using ", ceiling),
      "toxsign_clamped",
      call = call
    )
    return(as.integer(ceiling))
  }
  value
}

guard_total <- function(total, limit, max_records, page_size, call = rlang::caller_env()) {
  # Only applies when the caller asked for everything; an explicit limit is an
  # explicit decision.
  if (!is.null(limit)) {
    return(invisible(NULL))
  }
  ceiling <- max_records %||% tsx_limits$default_max_records
  if (ceiling <= 0) {
    return(invisible(NULL))
  }
  if (total > ceiling) {
    tsx_abort(
      c(
        paste0(
          format(total, big.mark = ","), " rows match (guard rail: ",
          format(ceiling, big.mark = ","), ")."
        ),
        "i" = "Narrow the filters, or pass limit = <n> to take the first n.",
        "i" = paste0(
          "To fetch them all: max_records = ", total, " (about ",
          format(ceiling(total / page_size), big.mark = ","), " requests)."
        )
      ),
      "toxsign_too_many_results",
      total = total,
      call = call
    )
  }
  invisible(NULL)
}

#' Envelope A: `{total, page, page_size, items}`
#'
#' @param stable_sort Value forced into `order_by` when the caller left it unset
#'   and the result may span pages. Without a sort, OFFSET/LIMIT guarantees
#'   neither uniqueness nor completeness. `NULL` for endpoints with no
#'   `order_by` (`/by-gene`), which rely on `dedupe_key` instead.
#' @param dedupe_key Field to deduplicate on when no stable sort exists.
#' @keywords internal
paginate_pages <- function(client, path, query = list(), limit = 100L,
                           page_size = tsx_limits$page_size_max,
                           max_records = NULL,
                           stable_sort = "recent",
                           dedupe_key = NULL,
                           progress = NULL,
                           call = rlang::caller_env()) {
  page_size <- clamp(page_size, tsx_limits$page_size_max, "page_size", call = call)
  if (!is.null(limit) && limit < page_size) page_size <- max(1L, as.integer(limit))

  # Decided before the first request so the sort applies from the start:
  # retro-fitting order_by would mean discarding and re-fetching page 1, since a
  # page read without ORDER BY is not consistent with pages read with one.
  may_span <- is.null(limit) || limit > page_size
  forced_sort <- !is.null(stable_sort) && may_span && is.null(query$order_by)
  if (forced_sort) query$order_by <- stable_sort

  payload <- tsx_get_json(client, path, c(query, list(page = 1L, page_size = page_size)), call = call)
  total <- as.integer(payload$total %||% 0L)
  items <- payload$items %||% list()

  if (total > page_size && may_span) {
    guard_total(total, limit, max_records, page_size, call = call)
    if (forced_sort) {
      tsx_warn(
        c(
          "This result spans several pages and the endpoint applies no sort order unless one is requested,",
          "!" = "so rows could repeat or be skipped. Using order_by = \"recent\".",
          "i" = "Pass order_by explicitly to silence this."
        ),
        "toxsign_unstable_pagination",
        call = call
      )
    }
  }

  show_progress <- isTRUE(progress) && may_span && total > page_size
  n_pages <- ceiling(total / page_size)
  if (show_progress) {
    cli::cli_progress_bar("Fetching", total = n_pages, .envir = rlang::caller_env())
  }

  collected <- list()
  seen <- character(0)
  yielded <- 0L
  # Counted separately from `yielded`: with dedupe_key a page can yield nothing,
  # and terminating on `yielded` would loop forever re-fetching the same page.
  consumed <- 0L
  page <- 1L

  repeat {
    for (item in items) {
      consumed <- consumed + 1L
      if (!is.null(dedupe_key)) {
        key <- as.character(item[[dedupe_key]] %||% "")
        if (key %in% seen) next
        seen <- c(seen, key)
      }
      yielded <- yielded + 1L
      collected[[yielded]] <- item
      if (!is.null(limit) && yielded >= limit) break
    }
    if (!is.null(limit) && yielded >= limit) break
    if (consumed >= total || !length(items)) break

    page <- page + 1L
    if (show_progress) cli::cli_progress_update(.envir = rlang::caller_env())
    payload <- tsx_get_json(
      client, path, c(query, list(page = page, page_size = page_size)),
      call = call
    )
    items <- payload$items %||% list()
  }
  if (show_progress) cli::cli_progress_done(.envir = rlang::caller_env())

  if (!is.null(dedupe_key) && yielded < total && is.null(limit)) {
    tsx_warn(
      c(
        paste0(
          "The server reported ", format(total, big.mark = ","), " rows but only ",
          format(yielded, big.mark = ","), " distinct ones came back."
        ),
        "i" = "This endpoint has no stable sort, so duplicates were dropped and some rows are probably missing."
      ),
      "toxsign_unstable_pagination",
      call = call
    )
  }

  collected
}

#' Envelopes B and B': `{total, items}` driven by limit/offset
#' @keywords internal
paginate_offset <- function(client, path, query = list(), limit = NULL,
                            page_size, ceiling, max_records = NULL,
                            call = rlang::caller_env()) {
  page_size <- clamp(page_size, ceiling, "limit", call = call)
  if (!is.null(limit) && limit < page_size) page_size <- max(1L, as.integer(limit))

  payload <- tsx_get_json(client, path, c(query, list(limit = page_size, offset = 0L)), call = call)
  total <- as.integer(payload$total %||% 0L)
  items <- payload$items %||% list()

  if (total > page_size && (is.null(limit) || limit > page_size)) {
    guard_total(total, limit, max_records, page_size, call = call)
  }

  collected <- list()
  yielded <- 0L
  offset <- 0L
  repeat {
    for (item in items) {
      yielded <- yielded + 1L
      collected[[yielded]] <- item
      if (!is.null(limit) && yielded >= limit) break
    }
    if (!is.null(limit) && yielded >= limit) break
    if (yielded >= total || !length(items)) break
    offset <- offset + length(items)
    payload <- tsx_get_json(
      client, path, c(query, list(limit = page_size, offset = offset)),
      call = call
    )
    items <- payload$items %||% list()
  }
  collected
}
