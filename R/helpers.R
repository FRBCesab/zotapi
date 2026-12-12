#' Build Zotero Collection Paths
#'
#' Constructs hierarchical paths for Zotero collections using their
#' identifiers and parent collection identifiers.
#'
#' Paths are constructed by traversing the parent collection hierarchy.
#' The `/` character is used as a separator, without surrounding spaces.
#'
#' @param collections a data.frame containing the collection identifiers,
#'   names and parent identifiers.
#'
#' @return The original data.frame with an additional `collection_path`
#'   character column.
#'
#' @noRd

.zapi_build_collection_paths <- function(collections) {
  # Handle empty results
  if (nrow(collections) == 0L) {
    collections$collection_path <- character()
    collections <- collections[,
      c(
        "collection_name",
        "collection_key",
        "parent_collection_key",
        "collection_path"
      )
    ]

    return(collections)
  }

  # Extract collection information
  collection_names <- collections$collection_name
  collection_keys <- collections$collection_key
  parent_collection_keys <- collections$parent_collection_key

  # Initialize paths
  collection_paths <- character(length(collection_keys))

  # Build individual collection paths
  for (i in seq_along(collection_keys)) {
    current_key <- collection_keys[[i]]
    path_names <- character()
    visited_keys <- character()

    repeat {
      # Prevent circular references
      if (current_key %in% visited_keys) {
        stop(
          "Circular reference detected in collection hierarchy.",
          call. = FALSE
        )
      }

      # Find current collection
      index <- match(current_key, collection_keys)

      # Check that collection exists
      if (is.na(index)) {
        stop(
          "Parent collection not found in collection hierarchy.",
          call. = FALSE
        )
      }

      # Record visited collection
      visited_keys <- c(visited_keys, current_key)

      # Add collection name to path
      path_names <- c(
        collection_names[[index]],
        path_names
      )

      # Retrieve parent collection
      parent_collection_key <- parent_collection_keys[[index]]

      # Stop at top-level collection
      if (is.na(parent_collection_key)) {
        break
      }

      current_key <- parent_collection_key
    }

    # Combine path components
    collection_paths[[i]] <- paste(
      path_names,
      collapse = "/"
    )
  }

  # Add collection paths
  collections$collection_path <- collection_paths

  # Order results
  collections <- collections[,
    c(
      "collection_name",
      "collection_key",
      "parent_collection_key",
      "collection_path"
    )
  ]

  collections[order(collections$collection_path, na.last = TRUE), ]
}
