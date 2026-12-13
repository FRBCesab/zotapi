#' Retrieve Zotero Bibliographic Items
#'
#' Retrieves all bibliographic items from either a Zotero user library or a
#' group library through the Zotero Web API.
#'
#' Items include their bibliographic metadata, creators, tags and associated
#' collection information.
#'
#' Notes and attachments are excluded.
#'
#' Items belonging to multiple collections are returned once for each
#' collection assignment. Items without a collection assignment are also
#' included.
#'
#' @param library_id a character string or a numeric value. The Zotero user or
#'   group library identifier.
#'
#' @param scope a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @param api_key (optional) a character string. The Zotero API key.
#'   If `NULL`, the key is retrieved from the `ZOTERO_API_KEY` environment
#'   variable. Users can configure this variable in their `.Renviron` file.
#'
#' @return A data.frame containing bibliographic metadata, creators,
#'   tags and collection information.
#'
#'   If no bibliographic items are found, an empty data.frame with
#'   the corresponding columns is returned.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Replace library_id with your Zotero user ID.
#' zapi_get_items(library_id = "<LIBRARY_ID>", scope = "user")
#' }

zapi_get_items <- function(
  library_id,
  scope,
  api_key = NULL
) {
  # Check library ID
  .zapi_check_library_id(library_id)

  # Convert library ID to character
  library_id <- as.character(library_id)

  # Check scope
  .zapi_check_scope(scope)

  # Build request URL
  url <- .zapi_build_request_url(
    scope = scope,
    identifier = library_id,
    endpoint = "items"
  )

  # Retrieve all items
  items <- .zapi_fetch_all(
    url = url,
    api_key = api_key
  )

  # Exclude notes and attachments
  items <- Filter(
    function(x) {
      !x$data$itemType %in% c("note", "attachment")
    },
    items
  )

  # Validate response structure
  .zapi_validate_items(items)

  # Format items
  result <- .zapi_format_items(items)

  # Retrieve collections
  collections <- zapi_get_collections(
    library_id = library_id,
    scope = scope,
    api_key = api_key
  )

  # Append collection information
  .zapi_append_collection_infos(
    items = result,
    collections = collections
  )
}
