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
