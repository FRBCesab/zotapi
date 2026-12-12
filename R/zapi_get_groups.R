#' Retrieve Zotero Groups
#'
#' Retrieves the groups accessible to a Zotero user through the API. By
#' default, returns group identifiers and names. Detailed group information can
#' optionally be retrieved.
#'
#' @param user_id a character string or a numeric The Zotero user identifier
#'   (numeric ID, not username).
#'
#' @param api_key (optional) a character string. The Zotero API key. If `NULL`,
#'   the key is retrieved from the `ZOTERO_API_KEY` environment variable.
#'   Users can configure this variable in their `.Renviron` file.
#'
#' @param detailed a logical. If `TRUE`, returns detailed information about
#'   each group. If `FALSE` (default), returns only group identifiers and names.
#'
#' @return A data.frame containing information about the groups accessible to
#' the user.
#'
#' If `detailed = FALSE`, the data.frame contains two columns:
#'   - `group_id`: Zotero group identifier (character string)
#'   - `group_name`: Group name
#'
#' If `detailed = TRUE`, the data.frame contains nine columns:
#'   - `group_id`: Zotero group identifier (character string)
#'   - `group_name`: Group name
#'   - `self_url`: URL of the group's API endpoint
#'   - `alternate_url`: URL of the group's Zotero webpage
#'   - `last_modified`: Date and time of the group's last modification
#'   - `num_items`: Number of items in the group's library
#'   - `group_type`: Group type (e.g. PublicClosed)
#'   - `library_editing`: Group library editing permissions
#'   - `library_reading`: Group library reading permissions
#'
#' If no groups are found, an empty data.frame with the corresponding columns
#' is returned.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Replace <USER_ID> with your Zotero user ID.
#' zapi_get_groups(user_id = "<USER_ID>")
#' }

zapi_get_groups <- function(
  user_id,
  detailed = FALSE,
  api_key = NULL
) {
  # Check 'detailed' arg
  .zapi_check_logical(
    x = detailed,
    arg_name = "detailed"
  )

  # Check 'user_id' arg
  .zapi_check_user_id(user_id)

  # Convert user_id to character
  user_id <- as.character(user_id)

  # Build request URL
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = user_id,
    endpoint = "groups"
  )

  # Retrieve all groups
  groups <- .zapi_fetch_all(
    url = url,
    api_key = api_key
  )

  # Validate response structure
  .zapi_validate_groups(
    groups = groups,
    detailed = detailed
  )

  # Format results
  .zapi_format_groups(
    groups = groups,
    detailed = detailed
  )
}
