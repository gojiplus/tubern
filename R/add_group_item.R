#' Add Group Item
#'
#' @param resource_details Named nested list. Required. Must provide:
#' groupId, resource.id
#' @param \dots Additional arguments passed to \code{\link[tubern]{tubern_POST}}.
#'
#' @return named list
#'
#' @export
#'
#' @references \url{https://developers.google.com/youtube/analytics/reference/groupItems/insert}
#'
#' @examples
#' \dontrun{
#' add_group_item(list(groupId = "group_id", resource = list(id = "video_id")))
#' }
add_group_item <- function(resource_details, ...) {
  assert_list(resource_details, .var.name = "resource_details")

  tubern_POST("groupItems", body = resource_details, ...)
}
