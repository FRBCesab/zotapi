#' Retrieve Zotero Collection Items
#'
#' Retrieves all bibliographic items belonging to a specific collection from a
#' Zotero user or group library through the Zotero Web API.
#'
#' Items include their bibliographic metadata, creators, tags and associated
#' collection information.
#'
#' Notes and attachments are excluded.
#'
#' Items belonging to multiple collections are returned once for each
#' collection assignment.
#'
#' @param library_id a character string or numeric value. The Zotero user or
#'   group library identifier.
#'
#' @param scope a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @param collection_key a character string. The Zotero collection identifier.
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
#' zapi_get_collection_items(
#'   library_id = "<LIBRARY_ID>",
#'   scope = "user",
#'   collection_key = "<COLLECTION_KEY>"
#' )
#' }

zapi_get_collection_items <- function(
  library_id,
  scope,
  collection_key,
  api_key = NULL
) {
  # Check library ID
  .zapi_check_library_id(library_id)

  # Convert library ID to character
  library_id <- as.character(library_id)

  # Check scope
  .zapi_check_scope(scope)

  # Check collection key
  .zapi_check_key(collection_key)

  # Build request URL
  url <- .zapi_build_request_url(
    scope = scope,
    identifier = library_id,
    endpoint = paste0(
      "collections/",
      collection_key,
      "/items"
    )
  )

  # Retrieve all items
  items <- .zapi_fetch_all(
    url = url,
    api_key = api_key
  )

  # Exclude notes and attachments
  items <- .zapi_filter_items(items)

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
  result <- .zapi_append_collection_infos(
    items = result,
    collections = collections
  )

  # Keep only assignments belonging to the requested collection
  result <- result[
    !is.na(result$collection_key) &
      result$collection_key == collection_key,
    ,
    drop = FALSE
  ]

  rownames(result) <- NULL

  result
}
