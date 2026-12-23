test_that("old caches are rejected before browser authorization", {
  path <- withr::local_tempfile()
  old <- structure(list(value = "fixture"), class = "Token2.0")
  saveRDS(old, path)
  local_mocked_bindings(oauth_flow_auth_code = function(...) stop("browser opened"))
  expect_error(yt_oauth("id.apps.googleusercontent.com", "secret", token = path),
               "different .*token.* path")
  expect_identical(readRDS(path), old)
})

test_that("an expired cache without a client gives actionable advice", {
  token <- fake_token()
  token$expires_at <- 1
  withr::local_options(google_token = token, tubern.oauth_client = NULL)
  expect_error(yt_access_token(), "app_id")
  token$refresh_token <- "fixture"
  withr::local_options(google_token = token)
  expect_error(yt_access_token(), "app_id")
})

test_that("a saved token is private", {
  skip_on_os("windows")
  path <- withr::local_tempfile()
  .save_token_file(fake_token(), path)
  expect_equal(as.integer(file.mode(path)), strtoi("600", 8))
})

test_that("rejected refresh credentials have a working sign-in path", {
  path <- withr::local_tempfile()
  token <- fake_token()
  token$expires_at <- 1
  token$refresh_token <- "old"
  saveRDS(token, path)
  withr::local_options(google_token = token, tubern.oauth_client = list())
  local_mocked_bindings(
    oauth_flow_refresh = function(...) stop("invalid_grant"),
    oauth_flow_auth_code = function(...) fake_token()
  )
  expect_error(yt_access_token(), "reauthenticate = TRUE")
  yt_oauth("id.apps.googleusercontent.com", "secret", token = path, reauthenticate = TRUE)
  expect_identical(readRDS(path), fake_token())
})

test_that("a requested scope cannot silently reuse a different grant", {
  path <- withr::local_tempfile()
  token <- fake_token()
  token$scope <- paste(.get_oauth_scopes("analytics"), collapse = " ")
  saveRDS(token, path)
  withr::local_options(google_token = NULL, tubern.oauth_client = NULL)
  expect_error(yt_oauth(scope = "monetary", token = path), "scope")
  expect_error(yt_oauth(scope = "invalid", token = path), class = "tubern_parameter_error")
  yt_oauth(scope = "analytics", token = path)
  expect_identical(getOption("google_token"), token)
})

test_that("diagnostics distinguish a cached token from a validated grant", {
  token <- fake_token()
  token$expires_at <- 1
  withr::local_options(google_token = token)
  local_mocked_bindings(
    req_perform = function(...) httr2::response(200),
    check_api_quota = function(...) invisible(NULL)
  )
  report <- capture.output(yt_diagnose())
  expect_true(any(grepl("expired", report)))
  expect_false(any(grepl("validation passed", report)))
})
