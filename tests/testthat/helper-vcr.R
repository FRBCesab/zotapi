##
## Setup VCR
##

api_key <- Sys.getenv("ZOTERO_API_KEY", unset = "")

filter_sensitive_data <- if (nzchar(api_key)) {
  list("<ZOTERO_API_KEY>" = api_key)
} else {
  list()
}

invisible(
  vcr::vcr_configure(
    filter_sensitive_data = filter_sensitive_data,
    dir = "_fixtures",
    log = FALSE,
    log_opts = list(file = "console")
  )
)
