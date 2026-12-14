#' Check Zotero User/Library ID
#'
#' Checks a Zotero user/library identifier and returns it as a character string.
#'
#' @param library_id a numeric or character string. The Zotero user/library
#'   identifier.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_check_library_id <- function(library_id) {
  # Validate type
  if (!is.numeric(library_id) && !is.character(library_id)) {
    stop(
      "Argument 'library_id' must be a numeric or character identifier.",
      call. = FALSE
    )
  }

  # Validate value
  if (
    length(library_id) != 1L ||
      is.na(library_id) ||
      !grepl("^[0-9]+$", as.character(library_id)) ||
      !is.finite(suppressWarnings(as.numeric(library_id))) ||
      as.numeric(library_id) <= 0
  ) {
    stop(
      "Argument 'library_id' must be a positive numeric identifier.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


#' Check Logical Argument
#'
#' Checks that an argument is a single non-missing logical value.
#'
#' @param x The argument to validate.
#'
#' @param arg_name The name of the argument.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_check_logical <- function(x, arg_name) {
  if (
    !is.logical(x) ||
      length(x) != 1L ||
      is.na(x)
  ) {
    stop(
      sprintf(
        "Argument '%s' must be TRUE or FALSE.",
        arg_name
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}



#' Check Zotero Library Scope
#'
#' Checks that a library scope is either `"user"` or `"group"`.
#'
#' @param scope a character string specifying the Zotero library scope.
#'   Must be either `"user"` or `"group"`.
#'
#' @return Invisibly returns `TRUE` if the argument is valid. 
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_check_scope <- function(scope) {
  # Validate type and length
  if (
    !is.character(scope) ||
      length(scope) != 1L ||
      is.na(scope)
  ) {
    stop(
      "Argument 'scope' must be either 'user' or 'group'.",
      call. = FALSE
    )
  }

  # Validate value
  if (!scope %in% c("user", "group")) {
    stop(
      "Argument 'scope' must be either 'user' or 'group'.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


#' Check Zotero Key
#'
#' Checks whether a Zotero item or collection key has a valid format.
#'
#' @param key a character string containing a Zotero item or collection key.
#'
#' @return Invisibly returns `TRUE` if the key is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_check_key <- function(key) {
  if (
    !is.character(key) ||
      length(key) != 1L ||
      is.na(key) ||
      !grepl("^[[:alnum:]]{8}$", key)
  ) {
    stop(
      "Argument 'key' must be an eight-character alphanumeric string.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
