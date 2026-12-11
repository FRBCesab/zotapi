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
#' Constructs the HTTP headers required for requests to the Zotero Web API,
#' including the accepted response format, API version and User-Agent.
#' Optionally includes API key authentication.
#'
#' @param api_key a character string. An optional Zotero API key. Must be a
#'   non-empty character string or `NULL`.
#'
#' @return A named character vector containing the HTTP request headers.
#'
#' @noRd

.zapi_build_http_headers <- function(api_key = NULL) {
  # Validate API key
  if (!is.null(api_key)) {
    if (
      !is.character(api_key) ||
        length(api_key) != 1L ||
        is.na(api_key) ||
        !nzchar(api_key)
    ) {
      stop(
        "Argument 'api_key' must be NULL or a non-empty character string.",
        call. = FALSE
      )
    }
  }

  # Build standard headers
  headers <- c(
    "Accept" = .ZOTERO_HEADER_HTTP_ACCEPT,
    "Zotero-API-Version" = .ZOTERO_API_VERSION,
    "User-Agent" = .zapi_build_user_agent()
  )

  # Add authentication header
  if (!is.null(api_key)) {
    headers <- c(
      headers,
      "Zotero-API-Key" = api_key
    )
  }

  headers
}
