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
