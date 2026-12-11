#' Get Zotero API Key
#'
#' Retrieves the Zotero API key from an explicit argument or the
#' `ZOTERO_API_KEY` environment variable.
#'
#' Users can configure the `ZOTERO_API_KEY` environment variable in their
#' `.Renviron` file to make the API key available across R sessions.
#'
#' @param api_key an optional character string containing the Zotero API key.
#'   If `NULL`, the function attempts to retrieve the key from the
#'   `ZOTERO_API_KEY` environment variable.
#'
#' @return A character string containing the API key.
#'
#' @noRd

.zapi_get_api_key <- function(api_key = NULL) {
  # Retrieve API key from environment variable
  if (is.null(api_key)) {
    api_key <- Sys.getenv("ZOTERO_API_KEY", unset = NA_character_)
  }

  # Validate API key
  if (
    !is.character(api_key) ||
      length(api_key) != 1L ||
      is.na(api_key) ||
      !nzchar(trimws(api_key))
  ) {
    stop(
      paste0(
        "A valid Zotero API key must be provided ",
        "through 'api_key' or the 'ZOTERO_API_KEY' ",
        "environment variable."
      ),
      call. = FALSE
    )
  }

  api_key
}
