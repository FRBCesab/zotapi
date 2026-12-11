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
