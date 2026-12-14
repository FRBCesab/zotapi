##
## Setup VCR
##

# Fake API key for CI/CD
if (Sys.getenv("ZOTERO_API_KEY") == "") {
  Sys.setenv(ZOTERO_API_KEY = "fake-api-key")
}

if (Sys.getenv("ZOTERO_USER_ID") == "") {
  Sys.setenv(ZOTERO_USER_ID = "9999999")
}

filter_sensitive_data <- list(
  "<ZOTERO_API_KEY>" = Sys.getenv("ZOTERO_API_KEY"),
  "<ZOTERO_USER_ID>" = Sys.getenv("ZOTERO_USER_ID")
)


invisible(
  vcr::vcr_configure(
    filter_sensitive_data = filter_sensitive_data,
    dir = "_fixtures",
    log = FALSE,
    log_opts = list(file = "console")
  )
)
