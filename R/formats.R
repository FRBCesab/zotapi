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
#'   - `self_url`: URL of the group's API endpoint
#'   - `alternate_url`: URL of the group's Zotero webpage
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
      group_id = character(),
      group_name = character(),
      self_url = character(),
      alternate_url = character(),
      last_modified = character(),
      num_items = integer(),
      group_type = character(),
      library_editing = character(),
      library_reading = character(),
      stringsAsFactors = FALSE
    )
  } else {
    result <- data.frame(
      group_id = character(),
      group_name = character(),
      stringsAsFactors = FALSE
    )
  }

  # Handle empty results
  if (length(groups) == 0L) {
    return(result)
  }

  # Extract basic information
  result <- data.frame(
    group_id = vapply(
      groups,
      function(x) as.character(x$id),
      character(1)
    ),
    group_name = vapply(
      groups,
      function(x) x$data$name,
      character(1)
    ),
    stringsAsFactors = FALSE
  )

  # Return basic information
  if (!detailed) {
    return(result)
  }

  # Extract detailed information
  detailed_result <- data.frame(
    self_url = vapply(
      groups,
      function(x) x$links$self$href,
      character(1)
    ),
    alternate_url = vapply(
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

  cbind(result, detailed_result)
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
