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


#' Format Zotero Bibliographic Items
#'
#' Extracts and formats bibliographic metadata from items returned by the
#' Zotero Web API.
#'
#' Each row represents one bibliographic item and one collection assignment.
#' Items belonging to multiple collections are therefore represented by
#' multiple rows.
#'
#' Notes and attachments are excluded.
#'
#' @param items a validated list of items returned by the Zotero Web API.
#'
#' @return A data frame containing bibliographic metadata, creators, tags and
#'   collection identifiers. All columns are character.
#'
#' @noRd

.zapi_format_items <- function(items) {
  # Define output columns
  output_fields <- unname(.ZOTERO_ITEM_FIELDS)

  # Exclude notes and attachments
  items <- .zapi_filter_items(items)

  # Return an empty data frame with the expected structure
  if (length(items) == 0L) {
    output <- stats::setNames(
      replicate(
        length(output_fields),
        character(),
        simplify = FALSE
      ),
      output_fields
    )

    return(
      as.data.frame(
        output,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }

  # Extract a scalar character field
  get_character <- function(x, field) {
    value <- x[[field]]

    if (
      is.null(value) ||
        !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(value)
    ) {
      return(NA_character_)
    }

    value
  }

  # Define fields requiring specialized formatting
  special_fields <- c(
    "author",
    "editor",
    "bookAuthor",
    "tags",
    "dateAdded",
    "dateModified",
    "collectionKey"
  )

  # Format individual items
  rows <- lapply(items, function(item) {
    data <- item$data

    # Format standard metadata and bibliographic fields
    fields <- lapply(
      setdiff(names(.ZOTERO_ITEM_FIELDS), special_fields),
      function(field) {
        if (field == "key") {
          get_character(item, field)
        } else {
          get_character(data, field)
        }
      }
    )

    names(fields) <- unname(
      .ZOTERO_ITEM_FIELDS[
        setdiff(names(.ZOTERO_ITEM_FIELDS), special_fields)
      ]
    )

    # Format creators
    creators <- as.list(
      .zapi_format_item_creators(data$creators)
    )

    # Format tags
    tags <- list(
      tags = .zapi_format_item_tags(data$tags)
    )

    # Format timestamps
    timestamps <- list(
      date_added = get_character(data, "dateAdded"),
      date_modified = get_character(data, "dateModified")
    )

    # Extract collection assignments
    collection_keys <- unlist(
      data$collections,
      use.names = FALSE
    )

    if (length(collection_keys) == 0L) {
      collection_keys <- NA_character_
    }

    # Expand collection assignments
    lapply(collection_keys, function(collection_key) {
      collection <- list(
        collection_key = collection_key
      )

      c(
        fields,
        creators,
        tags,
        timestamps,
        collection
      )
    })
  })

  # Flatten item and collection assignments
  rows <- unlist(rows, recursive = FALSE)

  # Construct output columns in the defined order
  output <- lapply(output_fields, function(field) {
    vapply(
      rows,
      function(row) row[[field]],
      character(1)
    )
  })

  names(output) <- output_fields

  # Construct data frame
  output <- as.data.frame(
    output,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  rownames(output) <- NULL

  output
}


#' Append Collection Information to Zotero Items
#'
#' Adds collection names and hierarchical paths to a data frame of formatted
#' Zotero bibliographic items.
#'
#' Collection information is matched using collection identifiers. Items
#' without a collection assignment, or whose collection identifier cannot be
#' found, receive NA values.
#'
#' The original rows and their order are preserved.
#'
#' @param items a data.frame of formatted Zotero bibliographic items,
#'   containing a `collection_key` column. Typically the output of
#'   .zapi_format_items().
#'
#' @param collections a data.frame returned by [zapi_get_collections()],
#'   containing `collection_key`, `collection_name` and `collection_path`
#' columns.
#'
#' @return A data.frame containing the original item information with two
#'   additional columns: `collection_name` and `collection_path`.
#'
#' @noRd

.zapi_append_collection_infos <- function(items, collections) {
  # Validate items
  if (!is.data.frame(items)) {
    stop(
      "Argument 'items' must be a data frame.",
      call. = FALSE
    )
  }

  if (!"collection_key" %in% names(items)) {
    stop(
      "Argument 'items' must contain a 'collection_key' column.",
      call. = FALSE
    )
  }

  if (!is.character(items$collection_key)) {
    stop(
      "Column 'items$collection_key' must be a character vector.",
      call. = FALSE
    )
  }

  # Validate collections
  if (!is.data.frame(collections)) {
    stop(
      "Argument 'collections' must be a data frame.",
      call. = FALSE
    )
  }

  required_columns <- c(
    "collection_key",
    "collection_name",
    "collection_path"
  )

  missing_columns <- setdiff(
    required_columns,
    names(collections)
  )

  if (length(missing_columns) > 0L) {
    stop(
      sprintf(
        "Argument 'collections' must contain the following columns: %s.",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (
    !is.character(collections$collection_key) ||
      !is.character(collections$collection_name) ||
      !is.character(collections$collection_path)
  ) {
    stop(
      "Columns 'collection_key', 'collection_name' and ",
      "'collection_path' must be character vectors.",
      call. = FALSE
    )
  }

  # Match collection identifiers
  collection_index <- match(
    items$collection_key,
    collections$collection_key
  )

  # Append collection information
  items$collection_name <- collections$collection_name[
    collection_index
  ]

  items$collection_path <- collections$collection_path[
    collection_index
  ]

  items
}
