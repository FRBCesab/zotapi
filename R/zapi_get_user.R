#' Retrieve Zotero User Information
#'
#' Retrieves information about the Zotero user associated with an API key,
#' including the user identifier and username.
#'
#' @param api_key (optional) a character string. The Zotero API key. If `NULL`,
#'   the key is retrieved from the `ZOTERO_API_KEY` environment variable.
#'   Users can configure this variable in their `.Renviron` file.
#'
#' @return A data.frame with the follwing two columns:
#'   - `user_id`: Zotero user identifier (character string)
#'   - `username`: Zotero username.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' user <- zapi_get_user()
#' user$user_id
#' user$username
#' }

zapi_get_user <- function(api_key = NULL) {
  # Retrieve API key
  api_key <- .zapi_get_api_key(api_key)

  if (is.null(api_key)) {
    stop(
      "A valid Zotero API key is required.",
      call. = FALSE
    )
  }

  # Build request URL
  url <- "https://api.zotero.org/keys/current"

  # Perform HTTP request
  response <- .zapi_perform_request(
    url = url,
    api_key = api_key
  )

  # Parse response
  user <- .zapi_parse_response(response)

  # Validate response structure
  valid_user <- is.list(user) &&
    is.numeric(user$userID) &&
    length(user$userID) == 1L &&
    !is.na(user$userID) &&
    is.finite(user$userID) &&
    user$userID > 0 &&
    is.character(user$username) &&
    length(user$username) == 1L &&
    !is.na(user$username) &&
    nzchar(trimws(user$username))

  if (!valid_user) {
    stop(
      "Unexpected Zotero API response structure for user information.",
      call. = FALSE
    )
  }

  # Format results
  data.frame(
    user_id = as.character(user$userID),
    username = user$username,
    stringsAsFactors = FALSE
  )
}
