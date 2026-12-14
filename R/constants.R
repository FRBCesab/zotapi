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
  # Item metadata
  key = "item_key",
  itemType = "item_type",
  date = "date",
  author = "author",
  title = "title",
  abstractNote = "abstract",
  publicationTitle = "publication_name",
  volume = "volume",
  issue = "issue",
  pages = "pages",
  DOI = "doi",
  url = "url",
  editor = "editor",
  bookAuthor = "book_author",
  bookTitle = "book_title",
  publisher = "publisher",
  place = "place",
  edition = "edition",
  numPages = "num_pages",
  citationKey = "citation_key",
  ISBN = "isbn",
  ISSN = "issn",
  PMID = "pmid",
  PMCID = "pmcid",
  archiveID = "archive_id",
  archiveLocation = "archive_location",
  tags = "tags",
  dateAdded = "date_added",
  dateModified = "date_modified",
  collectionKey = "collection_key"
)

# Zotero creator types and corresponding output column names
.ZOTERO_CREATOR_TYPES <- c(
  author = "author",
  editor = "editor",
  bookAuthor = "book_author"
)
