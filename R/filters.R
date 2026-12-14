#' Filter Zotero Bibliographic Items
#'
#' Removes notes and attachments from a list of Zotero items.
#'
#' @param items a list of items returned by the Zotero Web API.
#'
#' @return A list containing only bibliographic items.
#'
#' @noRd

.zapi_filter_items <- function(items) {
  if (length(items) == 0L) {
    return(items)
  }

  items[
    !vapply(
      items,
      function(item) {
        item$data$itemType %in% c("note", "attachment")
      },
      logical(1)
    )
  ]
}
