#' Retrieve Zotero Collections
#'
#' Retrieves all collections accessible through the Zotero API from either a
#' user library or a group library, including nested subcollections.
#'
#' Each collection is returned with its identifier, name, parent collection
#' identifier and full hierarchical path.
#'
#' Collection paths use `/` as a separator without surrounding spaces.
#'
#' @param user_id a character string or a numeric value. The Zotero user
#'   identifier (numeric ID, not username).
#'
#' @param scope a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @param api_key (optional) a character string. The Zotero API key. If `NULL`,
#'   the key is retrieved from the `ZOTERO_API_KEY` environment variable.
#'   Users can configure this variable in their `.Renviron` file.
#'
#' @return A data.frame containing four columns:
#'   - `collection_name`: Collection name.
#'   - `collection_key`: Zotero collection identifier.
#'   - `parent_collection_key`: Parent collection identifier, or `NA` for
#'     top-level collections.
#'   - `collection_path`: Full hierarchical collection path.
#'
#' If no collections are found, an empty data.frame with the corresponding
#' columns is returned.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Replace USER_ID with your Zotero user ID.
#' zapi_get_collections(user_id = "<USER_ID>")
#' }

zapi_get_collections <- function(
  user_id,
  scope,
  api_key = NULL
) {
  # Check user ID
  .zapi_check_library_id(user_id)

  # Convert user ID to character
  user_id <- as.character(user_id)

  # Check scope
  .zapi_check_scope(scope)

  # Build request URL
  url <- .zapi_build_request_url(
    scope = scope,
    identifier = user_id,
    endpoint = "collections"
  )

  # Retrieve all collections
  collections <- .zapi_fetch_all(
    url = url,
    api_key = api_key
  )

  # Validate response structure
  .zapi_validate_collections(collections)

  # Format collections
  result <- .zapi_format_collections(collections)

  # Build hierarchical paths
  .zapi_build_collection_paths(result)
}
