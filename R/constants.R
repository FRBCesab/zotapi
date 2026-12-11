# Zotero API configuration
.ZOTERO_API_URL <- "https://api.zotero.org"
.ZOTERO_API_VERSION <- "3"

# HTTP request headers
.ZOTERO_HEADER_HTTP_ACCEPT <- "application/json"

# Zotero API default query parameters
.ZOTERO_DEFAULT_QUERY_PARAMS <- list(
  format = "json",
  include = "data",
  limit = 100,
  start = 0
)
