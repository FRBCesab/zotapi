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

# Zotero Item Fields
.ZOTERO_ITEM_FIELDS <- c(
  title = "title",
  date = "date",
  abstractNote = "abstract_note",
  publicationTitle = "publication_title",
  bookTitle = "book_title",
  publisher = "publisher",
  place = "place",
  volume = "volume",
  issue = "issue",
  edition = "edition",
  pages = "pages",
  numPages = "num_pages",
  DOI = "doi",
  url = "url",
  ISBN = "isbn",
  ISSN = "issn",
  PMID = "pmid",
  PMCID = "pmcid",
  archiveID = "archive_id",
  citationKey = "citation_key",
  archiveLocation = "archive_location"
)

.ZOTERO_ITEM_METADATA_FIELDS <- c(
  key = "item_key",
  itemType = "item_type",
  dateAdded = "date_added",
  dateModified = "date_modified"
)

# Zotero creator types and corresponding output column names
.ZOTERO_CREATOR_TYPES <- c(
  author = "author",
  editor = "editor",
  bookAuthor = "book_author"
)
