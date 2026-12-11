#' Get Zotero Library Endpoint
#'
#' Returns the API endpoint prefix corresponding to the specified Zotero
#' library type.
#'
#' @param library_type a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @return A character string containing the corresponding Zotero API endpoint
#' prefix.
#'
#' @noRd

.zapi_get_library_endpoint <- function(library_type) {
  # Validate library type
  if (
    !is.character(library_type) ||
      length(library_type) != 1L ||
      is.na(library_type) ||
      !library_type %in% c("user", "group")
  ) {
    stop(
      "Argument 'library_type' must be either 'user' or 'group'.",
      call. = FALSE
    )
  }

  # Return library endpoint prefix
  switch(
    library_type,
    user = "/users/",
    group = "/groups/"
  )
}


#' Build Zotero API Query Parameters
#'
#' Validates and prepares query parameters for requests to the Zotero Web API.
#' Default parameters are added automatically and can be overridden by
#' user-supplied values.
#'
#' @param query_params an optional named list containing additional or
#'   overriding Zotero API query parameters. Defaults to `NULL`.
#'
#' @return A named list containing the validated query parameters, including
#' default parameters.
#'
#' @noRd

.zapi_build_query_params <- function(query_params = NULL) {
  # Return default parameters when query_params is NULL
  if (is.null(query_params)) {
    return(.ZOTERO_DEFAULT_QUERY_PARAMS)
  }

  # Validate query_params type
  if (!is.list(query_params)) {
    stop(
      "Argument 'query_params' must be a named list or NULL.",
      call. = FALSE
    )
  }

  # Validate query parameter names
  if (length(query_params) > 0L) {
    query_names <- names(query_params)

    if (
      is.null(query_names) ||
        anyNA(query_names) ||
        any(!nzchar(trimws(query_names))) ||
        anyDuplicated(query_names)
    ) {
      stop(
        paste(
          "Argument 'query_params' must contain unique,",
          "non-empty parameter names."
        ),
        call. = FALSE
      )
    }
  }

  # Combine default and user-supplied parameters
  query_params <- utils::modifyList(
    .ZOTERO_DEFAULT_QUERY_PARAMS,
    query_params
  )

  query_params
}


#' Build Zotero API Request URL
#'
#' Constructs a complete Zotero Web API request URL for a personal or group
#' library. Automatically includes the default query parameters and allows
#' additional parameters to be supplied or default values to be overridden.
#'
#' @param library_type a character string specifying the library type.
#'   Supported values are `"user"` and `"group"`.
#'
#' @param library_id a character string containing the Zotero user or group
#'   library identifier.
#'
#' @param endpoint a character string specifying the API endpoint relative to
#'   the library path, such as `"items"`, `"items/top"` or `"collections"`.
#'
#' @param query_params an optional named list containing additional or
#'   overriding query parameters. Defaults to `NULL`.
#'
#' @return A character string containing the complete, URL-encoded Zotero API
#' request URL.
#'
#' @noRd

.zapi_build_request_url <- function(
  library_type,
  library_id,
  endpoint,
  query_params = NULL
) {
  # Validate library identifier
  if (
    !is.character(library_id) ||
      length(library_id) != 1L ||
      is.na(library_id) ||
      !nzchar(trimws(library_id)) ||
      grepl("[/?#]", library_id)
  ) {
    stop(
      paste(
        "Argument 'library_id' must be a non-empty character string without",
        "URL separators."
      ),
      call. = FALSE
    )
  }

  # Validate endpoint
  if (
    !is.character(endpoint) ||
      length(endpoint) != 1L ||
      is.na(endpoint) ||
      !nzchar(trimws(endpoint)) ||
      grepl("[?#]", endpoint)
  ) {
    stop(
      paste(
        "Argument 'endpoint' must be a non-empty character string",
        "without query or fragment components."
      ),
      call. = FALSE
    )
  }

  # Normalize endpoint path
  endpoint <- sub("^/+", "", endpoint)
  endpoint <- sub("/+$", "", endpoint)

  if (!nzchar(endpoint)) {
    stop(
      "Argument 'endpoint' must specify a valid API endpoint.",
      call. = FALSE
    )
  }

  # Get library endpoint prefix
  library_endpoint <- .zapi_get_library_endpoint(
    library_type
  )

  # Build base request URL
  url <- paste0(
    .ZOTERO_API_URL,
    library_endpoint,
    library_id,
    "/",
    endpoint
  )

  # Build query parameters
  query_params <- .zapi_build_query_params(
    query_params
  )

  # Add query parameters and encode URL
  httr2::url_modify(
    url,
    query = query_params
  )
}


#' Perform Zotero API Request
#'
#' Executes an HTTP GET request to the Zotero Web API. Builds the HTTP headers,
#' configures the request timeout, and checks the HTTP response.
#'
#' @param url a character string containing the request URL.
#'
#' @param api_key an optional character string containing the Zotero API key.
#'   If `NULL`, the function attempts to retrieve the key from the
#'   `ZOTERO_API_KEY` environment variable.
#'
#' @param timeout a positive integer. Maximum time in seconds allowed for the
#'   request. Defaults to 30 seconds.
#'
#' @return An HTTP response object returned by [httr2::req_perform()].
#'
#' @noRd

.zapi_perform_request <- function(
  url,
  api_key = NULL,
  timeout = 30
) {
  # Validate URL
  if (
    !is.character(url) ||
      length(url) != 1L ||
      is.na(url) ||
      !nzchar(url)
  ) {
    stop(
      "Argument 'url' must be a non-empty character string.",
      call. = FALSE
    )
  }

  # Validate timeout
  if (
    !is.numeric(timeout) ||
      length(timeout) != 1L ||
      is.na(timeout) ||
      !is.finite(timeout) ||
      timeout <= 0
  ) {
    stop(
      "Argument 'timeout' must be a positive finite number.",
      call. = FALSE
    )
  }

  # Build HTTP headers
  headers <- .zapi_build_http_headers(api_key)

  # Build HTTP request
  request <- httr2::request(url)

  request <- do.call(
    httr2::req_headers,
    c(list(request), as.list(headers))
  )

  request <- httr2::req_timeout(
    request,
    seconds = timeout
  )

  # Perform HTTP request
  request <- httr2::req_error(
    request,
    is_error = function(response) FALSE
  )

  response <- httr2::req_perform(request)

  # Check HTTP response
  .zapi_check_response(response)

  response
}
