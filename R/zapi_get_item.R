#' Retrieve a Zotero Bibliographic Item
#'
#' Retrieves a single bibliographic item from a Zotero user or group library
#' through the Zotero Web API.
#'
#' The returned item includes bibliographic metadata, creators, tags and
#' associated collection information.
#'
#' Notes and attachments are excluded.
#'
#' Items belonging to multiple collections are returned once for each
#' collection assignment. Items without a collection assignment are also
#' included.
#'
#' @param library_id a character string or numeric value. The Zotero user or
#'   group library identifier.
#'
#' @param scope a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @param item_key a character string. The Zotero item identifier.
#'
#' @param api_key (optional) a character string. The Zotero API key.
#'   If `NULL`, the key is retrieved from the `ZOTERO_API_KEY` environment
#'   variable.
#'
#' @return A data.frame containing bibliographic metadata, creators,
#'   tags and collection information.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' zapi_get_item(
#'   library_id = "<LIBRARY_ID>",
#'   scope = "user",
#'   item_key = "<ITEM_KEY>"
#' )
#' }

zapi_get_item <- function(
  library_id,
  scope,
  item_key,
  api_key = NULL
) {
  # Check library ID
  .zapi_check_library_id(library_id)

  # Convert library ID to character
  library_id <- as.character(library_id)

  # Check scope
  .zapi_check_scope(scope)

  # Check item key
  .zapi_check_key(item_key)

  # Build request URL
  url <- .zapi_build_request_url(
    scope = scope,
    identifier = library_id,
    endpoint = paste0("items/", item_key)
  )

  # Retrieve item
  response <- .zapi_perform_request(
    url = url,
    api_key = api_key
  )

  # Parse response
  item <- .zapi_parse_response(response)

  # Normalize single item response
  items <- list(item)

  # Exclude notes and attachments
  items <- .zapi_filter_items(items)

  # Validate response structure
  .zapi_validate_items(items)

  # Format item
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
