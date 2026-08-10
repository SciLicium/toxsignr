#' Download and parse a signature archive
#'
#' Two things about this endpoint drive the behaviour here. The archive **may be
#' empty** - a member appears only if its path is set on the server *and* the
#' file exists on disk, so a zero-entry ZIP is a valid response; missing members
#' come back as empty tibbles with the right columns rather than an error. And
#' the entity files hold **one column** on live data (bare Entrez ids), though
#' the two-column `entrez_id`/`symbol` form also parses.
#'
#' @param signature A `TSS...` id or UUID.
#' @param which Subset of `"up"`, `"down"`, `"interrogated"`, `"expression"`.
#' @param cache Reuse a previously downloaded archive.
#' @param refresh Force a download even when cached.
#' @param max_age Cache entries older than this many days are re-fetched.
#' @param client A [tsx_client()].
#'
#' @return A named list of tibbles.
#' @examples
#' \dontrun{
#' files <- tsx_signature_files("TSS463956")
#' files$up
#' files$expression
#' }
#' @export
tsx_signature_files <- function(signature,
                                which = NULL,
                                cache = TRUE,
                                refresh = FALSE,
                                max_age = 30,
                                client = default_client()) {
  payload <- archive_bytes(client, signature, cache, refresh, max_age)$payload
  parse_archive(payload, which)
}

#' Save the raw signature archive
#'
#' @inheritParams tsx_signature_files
#' @param dest Destination path. Defaults to `<tsx_id>.zip` in the working
#'   directory.
#' @return The path written, invisibly.
#' @export
tsx_download_signature <- function(signature, dest = NULL, cache = TRUE,
                                   client = default_client()) {
  result <- archive_bytes(client, signature, cache, refresh = FALSE, max_age = NULL)
  dest <- dest %||% paste0(result$key, ".zip")
  writeBin(result$payload, dest)
  invisible(dest)
}

TSX_ENTITY_MEMBERS <- c(
  up = "up_entities.tsv",
  down = "down_entities.tsv",
  interrogated = "interrogated_entities.tsv"
)
TSX_EXPRESSION_MEMBER <- "expression_values.tsv"
TSX_EXPRESSION_COLUMNS <- c("entrez_id", "symbol", "log2fc", "pvalue", "padj")

empty_entities <- function() {
  tibble::tibble(entrez_id = integer(0), symbol = character(0))
}

empty_expression <- function() {
  tibble::tibble(
    entrez_id = integer(0), symbol = character(0),
    log2fc = numeric(0), pvalue = numeric(0), padj = numeric(0)
  )
}

# The files carry no header flag, so detect one the way the server does.
looks_like_header <- function(cell) is.na(suppressWarnings(as.integer(cell)))

parse_entities <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) {
    return(empty_entities())
  }
  parts <- strsplit(lines, "\t", fixed = TRUE)
  if (looks_like_header(parts[[1]][1])) {
    parts <- parts[-1]
  }
  if (!length(parts)) {
    return(empty_entities())
  }

  entrez <- vapply(parts, function(p) trimws(p[1]), character(1))
  symbol <- vapply(parts, function(p) if (length(p) > 1) trimws(p[2]) else NA_character_, character(1))
  # "NA" and "" both mean "no symbol" in these files.
  symbol[symbol %in% c("", "NA")] <- NA_character_

  tibble::tibble(
    entrez_id = suppressWarnings(as.integer(entrez)),
    symbol = symbol
  )
}

parse_expression <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) {
    return(empty_expression())
  }
  parts <- strsplit(lines, "\t", fixed = TRUE)
  if (looks_like_header(parts[[1]][1])) {
    parts <- parts[-1]
  }
  if (!length(parts)) {
    return(empty_expression())
  }

  width <- length(TSX_EXPRESSION_COLUMNS)
  cell <- function(p, i) if (length(p) >= i) trimws(p[i]) else NA_character_
  symbol <- vapply(parts, cell, character(1), 2L)
  symbol[symbol %in% c("", "NA")] <- NA_character_

  tibble::tibble(
    entrez_id = suppressWarnings(as.integer(vapply(parts, cell, character(1), 1L))),
    symbol = symbol,
    log2fc = suppressWarnings(as.numeric(vapply(parts, cell, character(1), 3L))),
    pvalue = suppressWarnings(as.numeric(vapply(parts, cell, character(1), 4L))),
    padj = suppressWarnings(as.numeric(vapply(parts, cell, character(1), 5L)))
  )
}

parse_archive <- function(payload, which = NULL, call = rlang::caller_env()) {
  tmp <- tempfile(fileext = ".zip")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(payload, tmp)

  names_in_zip <- tryCatch(utils::unzip(tmp, list = TRUE)$Name, error = function(e) character(0))
  if (!length(names_in_zip)) {
    tsx_warn(
      c(
        "The download archive is empty.",
        "i" = paste(
          "This signature has no gene list or expression file on the server",
          "(up_entity_number / has_expression are 0)."
        )
      ),
      "toxsign_empty_archive",
      call = call
    )
  }

  wanted <- which %||% c(names(TSX_ENTITY_MEMBERS), "expression")
  out <- list()
  for (key in wanted) {
    member <- if (identical(key, "expression")) TSX_EXPRESSION_MEMBER else TSX_ENTITY_MEMBERS[[key]]
    if (!member %in% names_in_zip) {
      out[[key]] <- if (identical(key, "expression")) empty_expression() else empty_entities()
      next
    }
    con <- unz(tmp, member)
    lines <- readLines(con, warn = FALSE)
    close(con)
    out[[key]] <- if (identical(key, "expression")) parse_expression(lines) else parse_entities(lines)
  }
  out
}

#' Where downloaded archives are cached
#'
#' `TOXSIGN_CACHE_DIR` overrides it.
#'
#' @return A path.
#' @export
tsx_cache_dir <- function() {
  override <- Sys.getenv("TOXSIGN_CACHE_DIR", "")
  root <- if (nzchar(override)) path.expand(override) else tools::R_user_dir("toxsignr", "cache")
  file.path(root, "signatures")
}

#' What is in the download cache
#'
#' @return A tibble.
#' @export
tsx_cache_info <- function() {
  index <- read_cache_index()
  if (!length(index)) {
    return(tibble::tibble(
      tsx_id = character(0), uuid = character(0),
      bytes = integer(0), downloaded_at = character(0)
    ))
  }
  tibble::tibble(
    tsx_id = names(index),
    uuid = vapply(index, function(e) as.character(e$uuid %||% NA), character(1)),
    bytes = vapply(index, function(e) as.integer(e$bytes %||% NA), integer(1)),
    downloaded_at = vapply(index, function(e) as.character(e$downloaded_at %||% NA), character(1))
  )
}

#' Empty the download cache
#'
#' @return The number of archives removed, invisibly.
#' @export
tsx_cache_clear <- function() {
  root <- tsx_cache_dir()
  files <- list.files(root, pattern = "\\.zip$", full.names = TRUE)
  unlink(files)
  unlink(file.path(root, "index.json"))
  invisible(length(files))
}

read_cache_index <- function() {
  path <- file.path(tsx_cache_dir(), "index.json")
  if (!file.exists(path)) {
    return(list())
  }
  tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) list())
}

write_cache_index <- function(index) {
  root <- tsx_cache_dir()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(index, auto_unbox = TRUE, pretty = TRUE), file.path(root, "index.json"))
}

archive_bytes <- function(client, signature, cache, refresh, max_age) {
  uuid <- resolve_signature_uuid(client, signature)
  # Key on the tsx_id so a UUID and its tsx_id share one cache entry.
  key <- if (grepl("^TSS", toupper(signature))) toupper(signature) else uuid
  path <- file.path(tsx_cache_dir(), paste0(key, ".zip"))

  if (cache && !refresh && file.exists(path)) {
    fresh <- is.null(max_age) ||
      difftime(Sys.time(), file.info(path)$mtime, units = "days") <= max_age
    if (fresh) {
      return(list(payload = readBin(path, "raw", file.info(path)$size), key = key))
    }
  }

  payload <- tsx_get_raw(client, paste0("/signatures/", uuid, "/download"))
  if (cache) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    # Write then rename, so a Ctrl-C never leaves a half-file that later reads
    # as a valid cache hit.
    tmp <- paste0(path, ".part")
    writeBin(payload, tmp)
    file.rename(tmp, path)

    index <- read_cache_index()
    index[[key]] <- list(
      uuid = uuid, bytes = length(payload),
      downloaded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
    )
    write_cache_index(index)
  }
  list(payload = payload, key = key)
}
