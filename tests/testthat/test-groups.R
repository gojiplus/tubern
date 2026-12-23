test_that("add_group constructs correct API call", {
  resource_details <- list(
    etag = "etag123",
    snippet = list(title = "hello"),
    contentDetails = list(itemType = "youtube#channel")
  )
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    list(method = method, path = path, query = query, body = body)
  }
  orig <- getFromNamespace(".api_request", ns = "tubern")
  on.exit(assignInNamespace(".api_request", orig, ns = "tubern"))
  assignInNamespace(".api_request", stub, ns = "tubern")
  res <- add_group(resource_details)
  expect_equal(res$method, "POST")
  expect_equal(res$path, "groups")
  expect_null(res$query)
  expect_equal(res$body, jsonlite::toJSON(resource_details, auto_unbox = TRUE))
})

test_that("list_groups constructs correct API call", {
  filter <- c(mine = "True")
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    list(method = method, path = path, query = query, body = body)
  }
  orig <- getFromNamespace(".api_request", ns = "tubern")
  on.exit(assignInNamespace(".api_request", orig, ns = "tubern"))
  assignInNamespace(".api_request", stub, ns = "tubern")
  res <- list_groups(filter = filter)
  expect_equal(res$method, "GET")
  expect_equal(res$path, "groups")
  expect_equal(res$query, as.list(filter))
  expect_null(res$body)
})

test_that("update_group constructs correct API call", {
  resource_details <- list(id = "grp123", snippet = list(title = "updated"))
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    list(method = method, path = path, query = query, body = body)
  }
  orig <- getFromNamespace(".api_request", ns = "tubern")
  on.exit(assignInNamespace(".api_request", orig, ns = "tubern"))
  assignInNamespace(".api_request", stub, ns = "tubern")
  res <- update_group(resource_details)
  expect_equal(res$method, "PUT")
  expect_equal(res$path, "groups")
  expect_null(res$query)
  expect_equal(res$body, jsonlite::toJSON(resource_details, auto_unbox = TRUE))
})

test_that("delete_group constructs correct API call", {
  stub <- function(method, path, query = NULL, body = NULL, ...) {
    list(method = method, path = path, query = query, body = body)
  }
  orig <- getFromNamespace(".api_request", ns = "tubern")
  on.exit(assignInNamespace(".api_request", orig, ns = "tubern"))
  assignInNamespace(".api_request", stub, ns = "tubern")
  res <- delete_group(id = "grp123")
  expect_equal(res$method, "DELETE")
  expect_equal(res$path, "groups")
  expect_equal(res$query, list(id = "grp123"))
  expect_equal(res$body, "")
})

test_that("group pages retain filters and resume after the last complete page", {
  queries <- list()
  local_mocked_bindings(tubern_GET = function(path, query, ...) {
    expect_identical(path, "groups")
    queries[[length(queries) + 1L]] <<- query
    switch(query$pageToken,
      start = list(items = list(list(id = "g1")), nextPageToken = "second"),
      second = list(items = list(list(
        id = "g2", snippet = list(title = "Lectures"),
        contentDetails = list(itemType = "youtube#video", itemCount = "12")
      )), nextPageToken = "last"),
      last = list(items = list(list(id = "g3")))
    )
  })
  groups <- list_groups(c(mine = TRUE), "start", max_pages = 2, simplify = TRUE)
  expect_identical(queries, list(
    list(mine = TRUE, pageToken = "start"), list(mine = TRUE, pageToken = "second")
  ))
  expect_identical(groups$group_id, c("g1", "g2"))
  expect_identical(groups$title, c(NA_character_, "Lectures"))
  expect_identical(groups$item_count, c(NA_integer_, 12L))
  expect_identical(attr(groups, "pages_read"), 2L)
  expect_identical(attr(groups, "next_page_token"), "last")
  last <- list_groups(c(mine = TRUE), attr(groups, "next_page_token"))
  expect_identical(last$items[[1]]$id, "g3")
  all_groups <- list_groups(c(mine = TRUE), "start", max_pages = Inf)
  expect_length(all_groups$items, 3L)
  expect_null(all_groups$nextPageToken)
})

test_that("group collection stops before revisiting a page", {
  calls <- 0L
  local_mocked_bindings(tubern_GET = function(path, query, ...) {
    calls <<- calls + 1L
    list(items = list(list(id = query$pageToken)),
         nextPageToken = if (calls == 1L) "b" else "a")
  })
  expect_error(
    list_groups(c(mine = TRUE), "a", max_pages = 4),
    class = "tubern_repeated_page_token_error"
  )
  expect_identical(calls, 2L)
})

test_that("group collection validates limits and keeps empty columns", {
  calls <- 0L
  local_mocked_bindings(tubern_GET = function(...) {
    calls <<- calls + 1L
    list(items = list(), nextPageToken = "another")
  })
  for (limit in list(0, -1, 1.5, NA, "2")) {
    expect_error(list_groups(c(mine = TRUE), max_pages = limit), "max_pages")
  }
  expect_error(list_groups(c(mine = TRUE), page_token = ""), "page_token")
  expect_error(list_groups(c(mine = TRUE), simplify = NA), "simplify")
  groups <- list_groups(c(mine = TRUE), simplify = TRUE)
  expect_identical(calls, 1L)
  expect_identical(nrow(groups), 0L)
  expect_named(groups, c("group_id", "title", "published_at", "item_type", "item_count"))
  expect_type(groups$item_count, "integer")
})
