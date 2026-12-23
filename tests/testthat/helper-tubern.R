skip_if_no_token <- function() {
  testthat::skip_on_cran()
  flag <- tolower(Sys.getenv("TUBERN_E2E"))
  testthat::skip_if(!flag %in% c("1", "true", "yes"), "Set TUBERN_E2E=true for live reads.")
  if (!inherits(getOption("google_token"), "httr2_token")) {
    testthat::skip("Call yt_oauth() before running live tests.")
  }
}

#' Create a mock API response for testing
#'
#' @param rows List of rows (each row is a vector of values)
#' @param column_headers List of column header definitions
#' @param query Optional query metadata
#' @return A list mimicking a YouTube Analytics API response
#' @keywords internal
mock_api_response <- function(rows = NULL,
                              column_headers = NULL,
                              query = list()) {
  if (is.null(column_headers)) {
    column_headers <- list(
      list(name = "day", dataType = "STRING"),
      list(name = "views", dataType = "INTEGER")
    )
  }

  if (is.null(rows)) {
    rows <- list(
      c("2023-01-01", "100"),
      c("2023-01-02", "200")
    )
  }

  list(
    kind = "youtubeAnalytics#resultTable",
    columnHeaders = column_headers,
    rows = rows,
    query = query
  )
}

#' Create a stub for API request that returns a mock response
#'
#' @param response The mock response to return
#' @return A function that can replace .api_request for testing
#' @keywords internal
create_api_stub <- function(response) {
  function(method, path, query = NULL, body = NULL, ...) {
    response
  }
}

#' Temporarily replace .api_request with a stub for testing
#'
#' @param stub_fn The stub function to use
#' @param code The code to execute with the stub in place
#' @return The result of evaluating the code
#' @keywords internal
with_api_stub <- function(stub_fn, code) {
  orig <- getFromNamespace(".api_request", ns = "tubern")
  on.exit(assignInNamespace(".api_request", orig, ns = "tubern"))
  assignInNamespace(".api_request", stub_fn, ns = "tubern")
  force(code)
}

#' A token shaped the way httr2 stores one
#'
#' For tests that only need a request to get as far as being sent. Lives here
#' rather than in a test file so every file can reach it.
#'
#' @return An object of class httr2_token
#' @keywords internal
fake_token <- function() {
  structure(
    list(token_type = "Bearer", access_token = "x"),
    class = "httr2_token"
  )
}

#' Call the live reports endpoint and return only its status code
#'
#' Used by the end-to-end tests to check what the API accepts, which is a
#' different question from what this package sends.
#'
#' @param token An httr2 token
#' @param query Query parameters
#' @return Integer HTTP status
#' @keywords internal
live_get <- function(token, query) {
  req <- httr2::request("https://youtubeanalytics.googleapis.com/v2/reports")
  req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_auth_bearer_token(req, token$access_token)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  httr2::resp_status(httr2::req_perform(req))
}
