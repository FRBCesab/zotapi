#' Build the HTTP User-Agent Header
#'
#' Constructs a User-Agent string identifying the `zotapi` package and the R
#' version currently in use.
#'
#' @return A character string containing the package name, package version and
#' R version.
#'
#' @noRd

.zapi_build_user_agent <- function() {
  package_version <- utils::packageVersion("zotapi")

  r_version <- getRversion()

  paste0(
    "zotapi/",
    package_version,
    " (R ",
    r_version,
    ")"
  )
}


#' Build Zotero API HTTP Request Headers
#'
#' Builds the HTTP headers required for requests to the Zotero Web API. The
#' authentication header is included only when an API key is available.
#'
#' @param api_key an optional character string containing the Zotero API key.
#'   If `NULL`, the function attempts to retrieve the key from the
#'   `ZOTERO_API_KEY` environment variable.
#'
#' @return A named character vector containing the HTTP request headers.
#'
#' @noRd

.zapi_build_http_headers <- function(api_key = NULL) {
  # Build standard headers
  headers <- c(
    "Accept" = .ZOTERO_HEADER_HTTP_ACCEPT,
    "Zotero-API-Version" = .ZOTERO_API_VERSION,
    "User-Agent" = .zapi_build_user_agent()
  )

  # Retrieve API key when available
  api_key <- .zapi_get_api_key(api_key)

  # Add authentication header when API key is available
  if (!is.null(api_key)) {
    headers <- c(
      headers,
      "Zotero-API-Key" = api_key
    )
  }

  headers
}
