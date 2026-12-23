#' Add Groups
#'
#' Creates a new channel group.
#'
#' @param resource_details Named nested list. Required. Must provide:
#' `snippet$title` and `contentDetails$itemType`.
#' @param \dots Additional arguments passed to \code{\link[tubern]{tubern_POST}}.
#'
#' @return named list
#'
#' @export
#'
#' @references \url{https://developers.google.com/youtube/analytics/reference/groups/insert}
#'
#' @examples
#' \dontrun{
#' add_group(list(
#'   snippet = list(
#'     title = "My Channel Group"
#'   ),
#'   contentDetails = list(itemType = "youtube#channel")
#' ))
#' }
add_group <- function(resource_details, ...) {
  assert_list(resource_details, .var.name = "resource_details")

  tubern_POST("groups", body = resource_details, ...)
}
