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


#' Validate Zotero Collections Response
#'
#' Validates the structure and consistency of a list of collections returned
#' by the Zotero Web API.
#'
#' Each collection must contain a valid key, a data list with a matching key
#' and a name, and a parent collection identifier or `FALSE` for top-level
#' collections.
#'
#' Collection keys must be unique, and all parent collection identifiers
#' must correspond to collections present in the response.
#'
#' @param collections a list containing the collections returned by the
#'   Zotero API.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_validate_collections <- function(collections) {
  # Validate collection list
  if (!is.list(collections)) {
    stop(
      "Unexpected Zotero API response structure for collections.",
      call. = FALSE
    )
  }

  # Handle empty results
  if (length(collections) == 0L) {
    return(invisible(TRUE))
  }

  # Validate individual collections
  valid_collections <- vapply(
    collections,
    function(x) {
      valid_basic <- is.list(x) &&
        is.character(x$key) &&
        length(x$key) == 1L &&
        !is.na(x$key) &&
        nzchar(x$key) &&
        is.list(x$data) &&
        is.character(x$data$key) &&
        length(x$data$key) == 1L &&
        !is.na(x$data$key) &&
        nzchar(x$data$key) &&
        identical(x$key, x$data$key) &&
        is.character(x$data$name) &&
        length(x$data$name) == 1L &&
        !is.na(x$data$name) &&
        nzchar(x$data$name)

      if (!valid_basic) {
        return(FALSE)
      }

      parent <- x$data$parentCollection

      is.logical(parent) &&
        length(parent) == 1L &&
        identical(parent, FALSE) ||
        (is.character(parent) &&
          length(parent) == 1L &&
          !is.na(parent) &&
          nzchar(parent))
    },
    logical(1)
  )

  if (!all(valid_collections)) {
    stop(
      "Unexpected Zotero API response structure for collections.",
      call. = FALSE
    )
  }

  # Extract collection keys
  collection_keys <- vapply(
    collections,
    function(x) x$key,
    character(1)
  )

  # Check for duplicate collection keys
  if (anyDuplicated(collection_keys) > 0L) {
    stop(
      "Duplicate collection keys found in Zotero API response.",
      call. = FALSE
    )
  }

  # Extract parent collection keys
  parent_collection_keys <- vapply(
    collections,
    function(x) {
      parent <- x$data$parentCollection

      if (identical(parent, FALSE)) {
        return(NA_character_)
      }

      parent
    },
    character(1)
  )

  # Check that parent collections exist
  missing_parents <- !is.na(parent_collection_keys) &
    !parent_collection_keys %in% collection_keys

  if (any(missing_parents)) {
    stop(
      paste(
        "One or more parent collections are missing from the Zotero API",
        "response."
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


#' Validate Zotero Items
#'
#' Validates the structure and consistency of a list of items returned by
#' the Zotero Web API.
#'
#' @param items a list of items returned by the Zotero Web API.
#'
#' @return Invisibly returns `TRUE` if the response structure is valid.
#'   Otherwise, throws an error.
#'
#' @noRd

.zapi_validate_items <- function(items) {
  # Validate overall structure
  if (!is.list(items) || is.data.frame(items)) {
    stop(
      "Argument 'items' must be a list.",
      call. = FALSE
    )
  }

  # Empty responses are valid
  if (length(items) == 0L) {
    return(invisible(TRUE))
  }

  # Validate individual items
  for (i in seq_along(items)) {
    item <- items[[i]]

    # Validate item structure
    if (
      !is.list(item) ||
        is.data.frame(item) ||
        is.null(names(item))
    ) {
      stop(
        sprintf("Item %d must be a named list.", i),
        call. = FALSE
      )
    }

    # Validate item key
    if (
      !"key" %in% names(item) ||
        !is.character(item$key) ||
        length(item$key) != 1L ||
        is.na(item$key) ||
        !nzchar(item$key)
    ) {
      stop(
        sprintf(
          "Item %d must contain a non-empty character 'key'.",
          i
        ),
        call. = FALSE
      )
    }

    # Validate item data
    if (
      !"data" %in% names(item) ||
        !is.list(item$data) ||
        is.data.frame(item$data) ||
        is.null(names(item$data))
    ) {
      stop(
        sprintf(
          "Item %d must contain a named list 'data'.",
          i
        ),
        call. = FALSE
      )
    }

    data <- item$data

    # Validate required character fields
    required_character_fields <- c(
      "key",
      "itemType",
      "title",
      "date"
    )

    for (field in required_character_fields) {
      if (
        !field %in% names(data) ||
          !is.character(data[[field]]) ||
          length(data[[field]]) != 1L ||
          is.na(data[[field]]) ||
          (field %in% c("key", "itemType") && !nzchar(data[[field]]))
      ) {
        stop(
          sprintf(
            "Item %d must contain a valid character 'data$%s'.",
            i,
            field
          ),
          call. = FALSE
        )
      }
    }

    # Check identifier consistency
    if (!identical(item$key, data$key)) {
      stop(
        sprintf(
          "Item %d has inconsistent 'key' and 'data$key' values.",
          i
        ),
        call. = FALSE
      )
    }

    # Validate required creators field
    if (
      !"creators" %in% names(data) ||
        !is.list(data$creators)
    ) {
      stop(
        sprintf(
          "Item %d must contain a list 'data$creators'.",
          i
        ),
        call. = FALSE
      )
    }

    # Validate optional tags
    if ("tags" %in% names(data) && !is.null(data$tags) && !is.list(data$tags)) {
      stop(
        sprintf(
          "Item %d field 'data$tags' must be a list.",
          i
        ),
        call. = FALSE
      )
    }

    # Validate optional collections
    if ("collections" %in% names(data) && !is.null(data$collections)) {
      collections <- data$collections

      if (
        !is.list(collections) &&
          !is.character(collections)
      ) {
        stop(
          sprintf(
            paste(
              "Item %d field 'data$collections' must be a list or",
              "character vector."
            ),
            i
          ),
          call. = FALSE
        )
      }

      if (length(collections) > 0L) {
        valid_collections <- vapply(
          collections,
          function(x) {
            is.character(x) &&
              length(x) == 1L &&
              !is.na(x) &&
              nzchar(x)
          },
          logical(1)
        )

        if (!all(valid_collections)) {
          stop(
            sprintf(
              paste(
                "Item %d field 'data$collections' must contain",
                "non-empty character identifiers."
              ),
              i
            ),
            call. = FALSE
          )
        }
      }
    }
  }

  invisible(TRUE)
}
