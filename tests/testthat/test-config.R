test_that("base URLs are normalised", {
  cases <- c(
    "https://api.toxsign.com" = "https://api.toxsign.com",
    "https://api.toxsign.com/" = "https://api.toxsign.com",
    # People paste the URL out of the Swagger page, prefix and all.
    "https://api.toxsign.com/api/v1" = "https://api.toxsign.com",
    "https://api.toxsign.com/api/v1/" = "https://api.toxsign.com",
    "https://api.toxsign.com/api" = "https://api.toxsign.com",
    "http://localhost:8080" = "http://localhost:8080"
  )
  for (given in names(cases)) {
    expect_equal(normalise_base_url(given), cases[[given]], info = given)
  }
})

test_that("bad base URLs are rejected", {
  for (bad in c("", "   ", "api.toxsign.com", "ftp://x.io")) {
    expect_error(normalise_base_url(bad), class = "toxsign_config")
  }
})

test_that("an explicit argument beats the environment", {
  withr::local_envvar(c(
    TOXSIGN_API_KEY = "tsx_from_env", TOXSIGN_BASE_URL = "https://env.example.com",
    TOXSIGN_CONFIG = withr::local_tempfile()
  ))
  settings <- resolve_settings(base_url = "https://arg.example.com", token = "tsx_explicit")
  expect_equal(settings$token, "tsx_explicit")
  expect_equal(settings$base_url, "https://arg.example.com")
})

test_that("the environment beats the config file", {
  path <- withr::local_tempfile(fileext = ".toml")
  withr::local_envvar(c(TOXSIGN_CONFIG = path, TOXSIGN_API_KEY = NA))
  tsx_save_token("tsx_from_file", base_url = "https://file.example.com")
  expect_equal(resolve_settings()$token, "tsx_from_file")

  withr::local_envvar(TOXSIGN_API_KEY = "tsx_from_env")
  expect_equal(resolve_settings()$token, "tsx_from_env")
})

test_that("named profiles are honoured", {
  path <- withr::local_tempfile(fileext = ".toml")
  withr::local_envvar(c(TOXSIGN_CONFIG = path, TOXSIGN_API_KEY = NA, TOXSIGN_BASE_URL = NA))
  tsx_save_token("tsx_prod", base_url = "https://prod.example.com", profile = "prod")
  tsx_save_token("tsx_local", base_url = "http://localhost:8080", profile = "local")

  local <- resolve_settings(profile = "local")
  expect_equal(local$base_url, "http://localhost:8080")
  expect_equal(local$token, "tsx_local")
})

test_that("an unknown explicit profile is an error", {
  path <- withr::local_tempfile(fileext = ".toml")
  withr::local_envvar(TOXSIGN_CONFIG = path)
  tsx_save_token("tsx_prod", profile = "prod")
  expect_error(resolve_settings(profile = "nope"), class = "toxsign_config")
})

test_that("the token file is written 0600 and not clobbered", {
  path <- withr::local_tempfile(fileext = ".toml")
  withr::local_envvar(TOXSIGN_CONFIG = path)
  tsx_save_token("tsx_one")
  expect_equal(substr(as.character(file.info(path)$mode), 1, 3), "600")
  expect_error(tsx_save_token("tsx_two"), class = "toxsign_config")
  expect_no_error(tsx_save_token("tsx_two", overwrite = TRUE))
})

test_that("a group-readable config file warns", {
  path <- withr::local_tempfile(fileext = ".toml")
  withr::local_envvar(TOXSIGN_CONFIG = path)
  tsx_save_token("tsx_secret")
  Sys.chmod(path, "0644")
  expect_warning(resolve_settings(), class = "toxsign_insecure_config")
})

test_that("the token never appears when a client is printed", {
  client <- test_client(token = "tsx_supersecret")
  printed <- paste(cli::cli_fmt(print(client)), collapse = " ")
  expect_false(grepl("tsx_supersecret", printed, fixed = TRUE))
  expect_match(printed, "authenticated")
  # It lives in a locked environment, not in the printable structure.
  expect_false(any(grepl(
    "tsx_supersecret",
    utils::capture.output(utils::str(unclass(client)[c("base_url", "profile")])),
    fixed = TRUE
  )))
})

test_that("whoami is NULL when anonymous", {
  expect_null(tsx_whoami(test_client()))
})

test_that("the Authorization header is sent, and redacted when printed", {
  client <- test_client(token = "tsx_supersecret")
  req <- build_request(client, "/auth/me")

  # httr2 stores redacted headers out of reach precisely so they cannot leak;
  # what we can and should assert is that printing never reveals the token.
  printed <- paste(utils::capture.output(print(req)), collapse = " ")
  expect_match(printed, "Authorization")
  expect_false(grepl("tsx_supersecret", printed, fixed = TRUE))
  expect_match(printed, "REDACTED")
})

test_that("no Authorization header is sent when anonymous", {
  req <- build_request(test_client(), "/signatures/facets")
  printed <- paste(utils::capture.output(print(req)), collapse = " ")
  expect_false(grepl("Authorization", printed, fixed = TRUE))
})

test_that("a versioned user agent is sent", {
  expect_match(tsx_user_agent(), "^toxsign-r/[0-9.]+ \\(httr2/")
})
