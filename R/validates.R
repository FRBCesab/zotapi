#' Validate Zotero Groups Response
#'
#' Validates the structure of a list of groups returned by the Zotero Web API.
#' Basic group information is always validated. Additional fields are validated
#' when detailed information is requested.
#'
#' @param groups a list containing the groups returned by the Zotero API.
#'
#' @param detailed a logical. If `TRUE`, validates the additional fields
#'   required for detailed group information. Defaults to `FALSE`.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_validate_groups <- function(groups, detailed = FALSE) {
  valid_groups <- vapply(
    groups,
    function(x) {
      valid_basic <- is.list(x) &&
        is.numeric(x$id) &&
        length(x$id) == 1L &&
        !is.na(x$id) &&
        is.finite(x$id) &&
        is.list(x$data) &&
        is.character(x$data$name) &&
        length(x$data$name) == 1L &&
        !is.na(x$data$name)

      if (!valid_basic || !detailed) {
        return(valid_basic)
      }

      is.list(x$links) &&
        is.list(x$links$self) &&
        is.character(x$links$self$href) &&
        length(x$links$self$href) == 1L &&
        !is.na(x$links$self$href) &&
        is.list(x$links$alternate) &&
        is.character(x$links$alternate$href) &&
        length(x$links$alternate$href) == 1L &&
        !is.na(x$links$alternate$href) &&
        is.list(x$meta) &&
        is.character(x$meta$lastModified) &&
        length(x$meta$lastModified) == 1L &&
        !is.na(x$meta$lastModified) &&
        is.numeric(x$meta$numItems) &&
        length(x$meta$numItems) == 1L &&
        !is.na(x$meta$numItems) &&
        is.finite(x$meta$numItems) &&
        x$meta$numItems >= 0 &&
        x$meta$numItems == floor(x$meta$numItems) &&
        is.character(x$data$type) &&
        length(x$data$type) == 1L &&
        !is.na(x$data$type) &&
        is.character(x$data$libraryEditing) &&
        length(x$data$libraryEditing) == 1L &&
        !is.na(x$data$libraryEditing) &&
        is.character(x$data$libraryReading) &&
        length(x$data$libraryReading) == 1L &&
        !is.na(x$data$libraryReading)
    },
    logical(1)
  )

  if (!all(valid_groups)) {
    stop(
      "Unexpected Zotero API response structure for groups.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
