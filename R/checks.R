#' Check Zotero User ID
#'
#' Checks a Zotero user identifier and returns it as a character string.
#'
#' @param user_id a numeric or character string. The Zotero user identifier.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_check_user_id <- function(user_id) {
  # Validate type
  if (!is.numeric(user_id) && !is.character(user_id)) {
    stop(
      "Argument 'user_id' must be a numeric or character identifier.",
      call. = FALSE
    )
  }

  # Validate value
  if (
    length(user_id) != 1L ||
      is.na(user_id) ||
      !grepl("^[0-9]+$", as.character(user_id)) ||
      !is.finite(suppressWarnings(as.numeric(user_id))) ||
      as.numeric(user_id) <= 0
  ) {
    stop(
      "Argument 'user_id' must be a positive numeric identifier.",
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
