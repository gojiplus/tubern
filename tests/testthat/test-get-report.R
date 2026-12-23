test_that("get_report validates ids parameter format", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_error(
      get_report(
        ids = "invalid", metrics = "views",
        start_date = "2023-01-01", end_date = "2023-01-31"
      ),
      class = "tubern_parameter_error"
    )
  })
})

test_that("get_report warns about an unknown metric but still sends it", {
  seen <- NULL
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    seen <<- query
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_warning(
      get_report(
        ids = "channel==MINE", metrics = "invalid_metric",
        start_date = "2023-01-01", end_date = "2023-01-31"
      ),
      class = "tubern_parameter_warning"
    )
  })
  # The point of warning rather than aborting: the request is still made, so a
  # metric YouTube has added but tubern has not learned about still works.
  expect_equal(seen$metrics, "invalid_metric")
})

test_that("get_report still refuses a metric we can name the mistake for", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_error(
      get_report(
        ids = "channel==MINE", metrics = "videoThumbnailImpressions",
        start_date = "2023-01-01", end_date = "2023-01-31"
      ),
      class = "tubern_parameter_error"
    )
  })
})

test_that("get_report requires start_date", {
  expect_error(
    get_report(ids = "channel==MINE", metrics = "views"),
    class = "tubern_parameter_error"
  )
})

test_that("get_report validates date format", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_error(
      get_report(
        ids = "channel==MINE", metrics = "views",
        start_date = "2023/01/01", end_date = "2023-01-31"
      ),
      class = "tubern_parameter_error"
    )
  })
})

test_that("get_report constructs correct query with valid parameters", {
  captured_query <- NULL
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    captured_query <<- query
    mock_api_response()
  }
  with_api_stub(stub, {
    get_report(
      ids = "channel==MINE", metrics = "views",
      start_date = "2023-01-01", end_date = "2023-01-31"
    )
    expect_equal(captured_query$metrics, "views")
    expect_equal(captured_query$startDate, "2023-01-01")
    expect_equal(captured_query$endDate, "2023-01-31")
  })
})

test_that("get_report handles multiple metrics", {
  captured_query <- NULL
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    captured_query <<- query
    mock_api_response()
  }
  with_api_stub(stub, {
    get_report(
      ids = "channel==MINE", metrics = "views,likes,comments",
      start_date = "2023-01-01", end_date = "2023-01-31"
    )
    expect_equal(captured_query$metrics, "views,likes,comments")
  })
})

test_that("get_report validates max_results bounds", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_error(
      get_report(
        ids = "channel==MINE", metrics = "views",
        start_date = "2023-01-01", end_date = "2023-01-31",
        max_results = 300
      ),
      "max_results"
    )
  })
})

test_that("get_report warns when using specific channel ID", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    mock_api_response()
  }
  with_api_stub(stub, {
    expect_warning(
      get_report(
        ids = "channel==UCiMg06DjcUk5FRiM3g5sqoQ",
        metrics = "views",
        start_date = "2023-01-01", end_date = "2023-01-31"
      ),
      "Using a specific channel ID may result in 404 errors",
      class = "tubern_parameter_warning"
    )

    expect_silent(
      get_report(
        ids = "channel==MINE", metrics = "views",
        start_date = "2023-01-01", end_date = "2023-01-31"
      )
    )
  })
})

test_that("get_report with real API works", {
  skip_on_cran()
  skip_if_no_token()

  get_info <- get_report(
    ids = "channel==MINE", metrics = "views",
    start_date = "2010-04-01", end_date = "2017-04-01"
  )
  expect_type(get_info, "list")
})

test_that("fractional report and group limits fail before any network call", {
  calls <- 0L
  local_mocked_bindings(tubern_GET = function(...) {
    calls <<- calls + 1L
    list()
  })
  report <- function(...) get_report("channel==MINE", "views", "last_7_days", ...)
  expect_error(report(max_results = 2 + 1e-9), "max_results")
  expect_error(report(start_index = 2 - 1e-9), "start_index")
  expect_error(list_groups(c(mine = TRUE), max_pages = 1 + 1e-9), "max_pages")
  expect_identical(calls, 0L)
})
