#' Format Zotero Groups
#'
#' Extracts group identifiers, names and, optionally, detailed information
#' from a list of groups returned by the Zotero Web API.
#'
#' @param groups a list containing the groups returned by the Zotero API.
#'
#' @param detailed a logical. If `TRUE`, includes additional information about
#'   each group. If `FALSE` (default), returns only group identifiers and names.
#'
#' @return A data.frame containing information about the groups.
#'
#' If `detailed = FALSE`, the data.frame contains two columns:
#'   - `group_id`: Zotero group identifier (character string)
#'   - `group_name`: Group name
#'
#' If `detailed = TRUE`, the data.frame contains nine columns:
#'   - `group_id`: Zotero group identifier (character string)
#'   - `group_name`: Group name
#'   - `zotero_url`: URL of the group's Zotero webpage
#'   - `last_modified`: Date and time of the group's last modification
#'   - `num_items`: Number of items in the group's library
#'   - `group_type`: Group type (e.g. PublicClosed)
#'   - `library_editing`: Group library editing permissions
#'   - `library_reading`: Group library reading permissions
#'
#' If no groups are found, an empty data.frame with the corresponding columns
#' is returned.
#'
#' @noRd

.zapi_format_groups <- function(groups, detailed = FALSE) {
  # Define output structure
  if (detailed) {
    result <- data.frame(
      group_name = character(),
      group_id = character(),
      zotero_url = character(),
      last_modified = character(),
      num_items = integer(),
      group_type = character(),
      library_editing = character(),
      library_reading = character(),
      stringsAsFactors = FALSE
    )
  } else {
    result <- data.frame(
      group_name = character(),
      group_id = character(),
      stringsAsFactors = FALSE
    )
  }

  # Handle empty results
  if (length(groups) == 0L) {
    return(result)
  }

  # Extract basic information
  result <- data.frame(
    group_name = vapply(
      groups,
      function(x) x$data$name,
      character(1)
    ),
    group_id = vapply(
      groups,
      function(x) as.character(x$id),
      character(1)
    ),
    stringsAsFactors = FALSE
  )

  # Return basic information
  if (!detailed) {
    result <- result[order(result$group_name, na.last = TRUE), ]
    return(result)
  }

  # Extract detailed information
  detailed_result <- data.frame(
    zotero_url = vapply(
      groups,
      function(x) x$links$alternate$href,
      character(1)
    ),
    last_modified = vapply(
      groups,
      function(x) x$meta$lastModified,
      character(1)
    ),
    num_items = vapply(
      groups,
      function(x) as.integer(x$meta$numItems),
      integer(1)
    ),
    group_type = vapply(
      groups,
      function(x) x$data$type,
      character(1)
    ),
    library_editing = vapply(
      groups,
      function(x) x$data$libraryEditing,
      character(1)
    ),
    library_reading = vapply(
      groups,
      function(x) x$data$libraryReading,
      character(1)
    ),
    stringsAsFactors = FALSE
  )

  result <- cbind(result, detailed_result)
  result[order(result$group_name, na.last = TRUE), ]
}


#' Format Zotero Collections
#'
#' Extracts collection identifiers, names and parent collection identifiers
#' from a list of collections returned by the Zotero Web API.
#'
#' Top-level collections have `NA` as their parent identifier.
#'
#' @param collections a list containing the collections returned by the
#'   Zotero API.
#'
#' @return A data.frame containing three columns:
#'   - `collection_key`: Zotero collection identifier.
#'   - `collection_name`: Collection name.
#'   - `parent_key`: Parent collection identifier, or `NA` for top-level
#'     collections.
#'
#' If no collections are found, an empty data.frame with the corresponding
#' columns is returned.
#'
#' @noRd

.zapi_format_collections <- function(collections) {
  # Define output structure
  result <- data.frame(
    collection_name = character(),
    collection_key = character(),
    parent_collection_key = character(),
    stringsAsFactors = FALSE
  )

  # Handle empty results
  if (length(collections) == 0L) {
    return(result)
  }

  # Extract collection information
  result <- data.frame(
    collection_name = vapply(
      collections,
      function(x) x$data$name,
      character(1)
    ),
    collection_key = vapply(
      collections,
      function(x) x$key,
      character(1)
    ),
    parent_collection_key = vapply(
      collections,
      function(x) {
        parent <- x$data$parentCollection

        if (identical(parent, FALSE)) {
          return(NA_character_)
        }

        parent
      },
      character(1)
    ),
    stringsAsFactors = FALSE
  )

  result
}


#' Format Zotero Item Creators
#'
#' Extracts and formats creators from a Zotero bibliographic item, separating
#' them by creator type.
#'
#' Creator names are formatted as "FirstName, LastName" when both name
#' components are available. Single-field creator names are returned directly.
#'
#' Multiple creators belonging to the same role are concatenated using "; " as
#' a separator.
#'
#' @param creators a list of creators returned by the Zotero Web API.
#'
#' @return A named character vector containing one element per supported
#' creator type. Missing creator types are represented by `NA_character_`.
#'
#' @noRd

.zapi_format_item_creators <- function(creators) {
  # Initialize output
  result <- stats::setNames(
    rep(NA_character_, length(.ZOTERO_CREATOR_TYPES)),
    unname(.ZOTERO_CREATOR_TYPES)
  )

  # Return initialized output when there are no creators
  if (length(creators) == 0L) {
    return(result)
  }

  # Extract creator names
  creator_names <- lapply(creators, function(creator) {
    # Single-field creator
    if (
      !is.null(creator$name) &&
        is.character(creator$name) &&
        length(creator$name) == 1L &&
        !is.na(creator$name) &&
        nzchar(creator$name)
    ) {
      return(creator$name)
    }

    # Two-field creator
    first_name <- creator$firstName
    last_name <- creator$lastName

    if (
      is.character(first_name) &&
        length(first_name) == 1L &&
        !is.na(first_name) &&
        nzchar(first_name) &&
        is.character(last_name) &&
        length(last_name) == 1L &&
        !is.na(last_name) &&
        nzchar(last_name)
    ) {
      return(paste(first_name, last_name, sep = ", "))
    }

    NA_character_
  })

  # Extract creator types
  creator_types <- vapply(
    creators,
    function(creator) {
      creator$creatorType
    },
    character(1)
  )

  # Format creators by type
  for (creator_type in names(.ZOTERO_CREATOR_TYPES)) {
    output_name <- .ZOTERO_CREATOR_TYPES[[creator_type]]

    selected <- creator_types == creator_type

    names_for_type <- unlist(
      creator_names[selected],
      use.names = FALSE
    )

    names_for_type <- names_for_type[
      !is.na(names_for_type)
    ]

    if (length(names_for_type) > 0L) {
      result[[output_name]] <- paste(
        names_for_type,
        collapse = "; "
      )
    }
  }

  result
}


#' Format Zotero Item Tags
#'
#' Extracts and concatenates tags from a Zotero bibliographic item.
#'
#' Multiple tags are separated using "; ".
#'
#' @param tags a list of tags returned by the Zotero Web API.
#'
#' @return A character string containing the item's tags, or `NA_character_` if
#'   no valid tags are available.
#'
#' @noRd

.zapi_format_item_tags <- function(tags) {
  # Return NA when no tags are available
  if (length(tags) == 0L) {
    return(NA_character_)
  }

  # Extract tag names
  tag_names <- vapply(
    tags,
    function(tag) {
      tag$tag
    },
    character(1)
  )

  # Remove missing and empty tags
  tag_names <- tag_names[
    !is.na(tag_names) & nzchar(tag_names)
  ]

  # Return NA when no valid tags remain
  if (length(tag_names) == 0L) {
    return(NA_character_)
  }

  # Concatenate tags
  paste(
    tag_names,
    collapse = "; "
  )
}
