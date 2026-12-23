#' List Groups
#'
#' @param filter Named Vector. Required. Only one of the two: id or mine.
#' id: Comma-separated list of YouTube group ID(s) to retrieve.
#' mine: Set to TRUE to retrieve all groups owned by the authenticated user.
#' @param page_token String. Optional. Identifies a specific page in the
#'   result set that should be returned.
#' @param \dots Additional arguments passed to \code{\link[tubern]{tubern_GET}}.
#'
#' @param max_pages Maximum number of pages to request. The default is one.
#'   Set to \code{Inf} to follow all page tokens. A repeated token raises
#'   a \code{tubern_repeated_page_token_error} before a page is requested twice.
#' @param simplify Return one row per group instead of a list.
#' @return A list with the collected items and the last page's
#'   \code{nextPageToken}, or a data frame with \code{group_id}, \code{title},
#'   \code{published_at}, \code{item_type}, and \code{item_count}. The data
#'   frame has a \code{pages_read} attribute and, if another page is available,
#'   a \code{next_page_token} attribute to pass back as \code{page_token}.
#'
#' @export
#'
#' @references \url{https://developers.google.com/youtube/analytics/reference/groups/list}
#'
#' @examples
#' \dontrun{
#' list_groups(filter = c(mine = TRUE))
#' groups <- list_groups(c(mine = TRUE), max_pages = 3, simplify = TRUE)
#' attr(groups, "next_page_token")
#' }
list_groups <- function(filter, page_token = NULL, ..., max_pages = 1, simplify = FALSE) {
  assert_string(page_token, null.ok = TRUE, min.chars = 1)
  if (!identical(max_pages, Inf)) assert_int(max_pages, lower = 1, tol = 0)
  assert_flag(simplify)

  query <- as.list(filter)
  query$pageToken <- page_token
  response <- tubern_GET("groups", query, ...)
  requested_tokens <- page_token
  pages_read <- 1L
  while (pages_read < max_pages && !is.null(response$nextPageToken)) {
    token <- response$nextPageToken
    if (token %in% requested_tokens) {
      tubern_abort(
        "YouTube returned a repeated page token. Stopped before requesting the same page twice.",
        class = "repeated_page_token"
      )
    }
    requested_tokens <- c(requested_tokens, token)
    query$pageToken <- token
    page <- tubern_GET("groups", query, ...)
    response$items <- c(response$items, page$items)
    response$nextPageToken <- page$nextPageToken
    pages_read <- pages_read + 1L
  }

  if (!simplify) return(response)
  groups <- group_rows(response$items)
  attr(groups, "pages_read") <- pages_read
  attr(groups, "next_page_token") <- response$nextPageToken
  groups
}

group_rows <- function(items) {
  field <- function(...) {
    path <- c(...)
    vapply(items, function(item) {
      value <- Reduce(`[[`, path, init = item)
      if (is.null(value)) NA_character_ else as.character(value)
    }, character(1), USE.NAMES = FALSE)
  }
  data.frame(
    group_id = field("id"),
    title = field("snippet", "title"),
    published_at = field("snippet", "publishedAt"),
    item_type = field("contentDetails", "itemType"),
    item_count = as.integer(field("contentDetails", "itemCount"))
  )
}
