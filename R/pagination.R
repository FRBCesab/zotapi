#' Get Zotero API Pagination Information
#'
#' Extracts pagination information from the HTTP headers of a Zotero API
#' response.
#'
#' @param response an HTTP response object returned by [httr2::req_perform()].
#'
#' @return A named list containing:
#'   - `total_results`: Total number of matching results, or `NULL` if the
#'     header is unavailable.
#'   - `next_url`: URL of the next page, or `NULL` if no additional page is
#'     available.
#'   - `has_next`: Logical indicating whether another page is available.
#'
#' @noRd

.zapi_get_pagination <- function(response) {
  # Validate response
  if (!inherits(response, "httr2_response")) {
    stop(
      "Argument 'response' must be an httr2 response object.",
      call. = FALSE
    )
  }

  # Extract total number of results
  total_results <- httr2::resp_header(
    response,
    "Total-Results"
  )

  if (!is.null(total_results)) {
    total_results <- trimws(total_results)

    if (
      length(total_results) != 1L ||
        is.na(total_results) ||
        !grepl("^[0-9]+$", total_results)
    ) {
      stop(
        "Invalid 'Total-Results' response header.",
        call. = FALSE
      )
    }

    total_results <- suppressWarnings(
      as.integer(total_results)
    )

    if (is.na(total_results)) {
      stop(
        "Invalid 'Total-Results' response header.",
        call. = FALSE
      )
    }
  }

  # Extract Link header
  link_header <- httr2::resp_header(
    response,
    "Link"
  )

  # Extract next page URL
  next_url <- NULL

  if (!is.null(link_header)) {
    next_link <- regexec(
      '<([^>]*)>\\s*;[^,]*\\brel\\s*=\\s*["\']?next["\']?',
      link_header,
      ignore.case = TRUE,
      perl = TRUE
    )

    matches <- regmatches(
      link_header,
      next_link
    )[[1L]]

    if (length(matches) >= 2L) {
      next_url <- matches[[2L]]
    }
  }

  # Return pagination information
  list(
    total_results = total_results,
    next_url = next_url,
    has_next = !is.null(next_url)
  )
}
