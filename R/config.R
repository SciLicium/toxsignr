#' Default TOXsIgN instance
#' @export
TSX_DEFAULT_BASE_URL <- "https://dev-api.toxsign.com"

#' Location of the toxsignr config file
#'
#' `TOXSIGN_CONFIG` overrides it outright. The file uses the same TOML schema as
#' the Python client, so one file can serve both.
#'
#' @return A path.
#' @export
tsx_config_path <- function() {
  override <- Sys.getenv("TOXSIGN_CONFIG", "")
  if (nzchar(override)) {
    return(path.expand(override))
  }
  file.path(tools::R_user_dir("toxsignr", "config"), "config.toml")
}

# A deliberately small TOML reader: this file only ever holds
# `default_profile` and `[profiles.<name>]` sections of key = "value" pairs,
# so a dependency on a full TOML parser is not worth it.
read_config <- function(path = tsx_config_path()) {
  if (!file.exists(path)) {
    return(list(profiles = list()))
  }
  warn_if_group_readable(path)

  lines <- readLines(path, warn = FALSE)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]

  config <- list(profiles = list())
  section <- NULL
  for (line in lines) {
    if (startsWith(line, "[")) {
      name <- gsub("^\\[|\\]$", "", line)
      section <- if (startsWith(name, "profiles.")) sub("^profiles\\.", "", name) else NULL
      if (!is.null(section)) config$profiles[[section]] <- list()
      next
    }
    parts <- regmatches(line, regexec('^([A-Za-z_]+)\\s*=\\s*"(.*)"\\s*$', line))[[1]]
    if (length(parts) != 3) next
    key <- parts[2]
    value <- parts[3]
    if (is.null(section)) config[[key]] <- value else config$profiles[[section]][[key]] <- value
  }
  config
}

warn_if_group_readable <- function(path) {
  if (.Platform$OS.type != "unix") {
    return(invisible(NULL))
  }
  mode <- file.info(path)$mode
  if (is.na(mode)) {
    return(invisible(NULL))
  }
  if (bitwAnd(as.integer(mode), as.integer(strtoi("077", 8L))) != 0L) {
    tsx_warn(
      c(
        paste0(path, " is readable by other users; it holds your API key."),
        "i" = paste0("Fix with: chmod 600 ", path)
      ),
      "toxsign_insecure_config"
    )
  }
  invisible(NULL)
}

#' Normalise a base URL
#'
#' Strips a trailing slash and any `/api` or `/api/v1` suffix. People copy the
#' URL out of the Swagger page, which already carries the prefix, and the client
#' appends it itself.
#'
#' @param raw A URL.
#' @return The host portion, without a trailing slash.
#' @keywords internal
normalise_base_url <- function(raw, call = rlang::caller_env()) {
  url <- sub("/+$", "", trimws(raw))
  if (!nzchar(url)) {
    tsx_abort_config("base_url is empty", call = call)
  }
  for (suffix in c("/api/v1", "/api")) {
    if (endsWith(url, suffix)) {
      url <- substr(url, 1, nchar(url) - nchar(suffix))
      break
    }
  }
  url <- sub("/+$", "", url)
  if (!grepl("^https?://", url)) {
    tsx_abort_config(
      paste0("base_url must start with http:// or https:// (got ", encodeString(raw, quote = '"'), ")"),
      call = call
    )
  }
  url
}

resolve_settings <- function(base_url = NULL,
                             token = NULL,
                             profile = NULL,
                             max_records = NULL,
                             call = rlang::caller_env()) {
  config <- read_config()
  profiles <- config$profiles %||% list()

  env_profile <- Sys.getenv("TOXSIGN_PROFILE", "")
  name <- profile %||% (if (nzchar(env_profile)) env_profile else NULL) %||% config$default_profile

  section <- list()
  if (!is.null(name)) {
    if (is.null(profiles[[name]])) {
      # Only fatal when explicitly asked for; a stale default_profile should not
      # break an otherwise well-specified call.
      if (!is.null(profile) || nzchar(env_profile)) {
        known <- if (length(profiles)) paste(sort(names(profiles)), collapse = ", ") else "none"
        tsx_abort_config(
          paste0(
            "unknown profile ", encodeString(name, quote = '"'),
            " in ", tsx_config_path(), " (known profiles: ", known, ")"
          ),
          call = call
        )
      }
      name <- NULL
    } else {
      section <- profiles[[name]]
    }
  }

  env_url <- Sys.getenv("TOXSIGN_BASE_URL", "")
  env_key <- Sys.getenv("TOXSIGN_API_KEY", "")
  env_max <- Sys.getenv("TOXSIGN_MAX_RECORDS", "")

  resolved_url <- base_url %||%
    (if (nzchar(env_url)) env_url else NULL) %||%
    section$base_url %||%
    TSX_DEFAULT_BASE_URL

  resolved_token <- token %||%
    (if (nzchar(env_key)) env_key else NULL) %||%
    section$token

  if (is.null(max_records) && nzchar(env_max)) {
    max_records <- as.integer(env_max)
  }

  list(
    base_url = normalise_base_url(resolved_url, call = call),
    token = resolved_token,
    profile = name,
    max_records = max_records
  )
}

#' Store an API key for reuse
#'
#' Writes the token to [tsx_config_path()] with mode 0600. Refuses to replace an
#' existing profile unless `overwrite = TRUE`.
#'
#' @param token The plaintext key, as shown once in the web app.
#' @param base_url Optional instance URL to store alongside it.
#' @param profile Profile name.
#' @param overwrite Replace an existing profile of that name?
#' @return The path written, invisibly.
#' @export
tsx_save_token <- function(token,
                           base_url = NULL,
                           profile = "default",
                           overwrite = FALSE) {
  path <- tsx_config_path()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  config <- read_config(path)
  profiles <- config$profiles %||% list()
  if (!is.null(profiles[[profile]]) && !overwrite) {
    tsx_abort_config(paste0(
      "profile ", encodeString(profile, quote = '"'), " already exists in ", path,
      "; pass overwrite = TRUE to replace it"
    ))
  }

  entry <- profiles[[profile]] %||% list()
  entry$token <- token
  if (!is.null(base_url)) entry$base_url <- normalise_base_url(base_url)
  profiles[[profile]] <- entry

  lines <- c(paste0('default_profile = "', config$default_profile %||% profile, '"'), "")
  for (pname in sort(names(profiles))) {
    lines <- c(lines, paste0("[profiles.", pname, "]"))
    values <- profiles[[pname]]
    for (key in sort(names(values))) {
      lines <- c(lines, paste0(key, ' = "', values[[key]], '"'))
    }
    lines <- c(lines, "")
  }

  # Create empty at 0600 first, so the secret is never briefly world-readable.
  if (!file.exists(path)) file.create(path)
  Sys.chmod(path, "0600")
  writeLines(lines, path)
  Sys.chmod(path, "0600")
  invisible(path)
}
