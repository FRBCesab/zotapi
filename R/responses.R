#' Check Zotero API HTTP Response
#'
#' Checks the HTTP status code of a Zotero API response. Successful responses
#' are returned unchanged. Unsuccessful responses generate informative error
#' messages.
#'
#' @param response an HTTP response object returned by [httr2::req_perform()].
#'
#' @return The original HTTP response object, invisibly, if the response is
#' successful.
#'
#' @noRd
.zapi_check_response <- function(response) {
  status <- httr2::resp_status(response)

  if (status >= 200L && status < 300L) {
    return(invisible(response))
  }

  message <- switch(
    as.character(status),

    "400" = "Bad request. Check the request parameters.",
    "401" = "Unauthorized. Authentication is required.",
    "403" = paste(
      "Forbidden. The API key may be invalid,",
      "or the requested library may not be accessible."
    ),
    "404" = "Not found. The requested resource does not exist.",
    "405" = "Method not allowed.",
    "429" = "Too many requests. The Zotero API rate limit has been exceeded.",
    "500" = "Internal server error on the Zotero API.",
    "503" = "Zotero API service temporarily unavailable.",

    paste("HTTP request failed with status code", status)
  )

  stop(message, call. = FALSE)
}


#' Parse Zotero API Response
#'
#' Parses the JSON body of an HTTP response returned by the Zotero Web API into
#' an R object.
#'
#' @param response an HTTP response object returned by [httr2::req_perform()].
#'
#' @param simplify a logical. If `TRUE`, simplifies JSON arrays and objects
#'   into appropriate R vectors and data frames.
#'   Defaults to `FALSE` to preserve the original JSON structure.
#'
#' @return An R object containing the parsed JSON response. Returns `NULL` when
#' the response body is empty.
#'
#' @noRd

.zapi_parse_response <- function(response, simplify = FALSE) {
  # Validate response
  if (!inherits(response, "httr2_response")) {
    stop(
      "Argument 'response' must be an httr2 response object.",
      call. = FALSE
    )
  }

  # Validate simplify
  if (
    !is.logical(simplify) ||
      length(simplify) != 1L ||
      is.na(simplify)
  ) {
    stop(
      "Argument 'simplify' must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  # Retrieve response body
  body <- tryCatch(
    httr2::resp_body_string(response),
    error = function(e) {
      if (
        grepl("Can't retrieve empty body", conditionMessage(e), fixed = TRUE)
      ) {
        return("")
      }

      stop(conditionMessage(e), call. = FALSE)
    }
  )

  # Handle empty response body
  if (!nzchar(trimws(body))) {
    return(NULL)
  }

  # Parse JSON response
  tryCatch(
    jsonlite::fromJSON(
      body,
      simplifyVector = simplify
    ),
    error = function(e) {
      stop(
        paste(
          "Failed to parse Zotero API JSON response:",
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
}
