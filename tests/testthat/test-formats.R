##
## .zapi_format_groups()
##

# Helper to create a valid basic group
make_basic_group <- function() {
  list(
    id = 123,
    data = list(
      name = "GRPNAME"
    )
  )
}

# Helper to create a valid detailed group
make_detailed_group <- function() {
  list(
    id = 123,
    links = list(
      self = list(
        href = "https://api.zotero.org/groups/123"
      ),
      alternate = list(
        href = "https://www.zotero.org/groups/GRPNAME"
      )
    ),
    meta = list(
      lastModified = "2026-09-21T13:47:12Z",
      numItems = 754
    ),
    data = list(
      id = 123,
      name = "GRPNAME",
      type = "PublicClosed",
      libraryEditing = "admins",
      libraryReading = "all"
    )
  )
}

test_that(".zapi_format_groups() returns basic group information", {
  groups <- list(
    make_basic_group()
  )

  result <- .zapi_format_groups(groups)

  expect_s3_class(result, "data.frame")

  expect_named(
    result,
    c("group_name", "group_id")
  )

  expect_identical(
    result$group_id,
    "123"
  )

  expect_identical(
    result$group_name,
    "GRPNAME"
  )

  expect_identical(
    nrow(result),
    1L
  )
})

test_that(".zapi_format_groups() returns detailed group information", {
  groups <- list(
    make_detailed_group()
  )

  result <- .zapi_format_groups(
    groups,
    detailed = TRUE
  )

  expect_s3_class(result, "data.frame")

  expect_named(
    result,
    c(
      "group_name",
      "group_id",
      "zotero_url",
      "last_modified",
      "num_items",
      "group_type",
      "library_editing",
      "library_reading"
    )
  )

  expect_identical(result$group_id, "123")
  expect_identical(result$group_name, "GRPNAME")

  expect_identical(
    result$zotero_url,
    "https://www.zotero.org/groups/GRPNAME"
  )

  expect_identical(
    result$last_modified,
    "2026-09-21T13:47:12Z"
  )

  expect_identical(result$num_items, 754L)
  expect_identical(result$group_type, "PublicClosed")
  expect_identical(result$library_editing, "admins")
  expect_identical(result$library_reading, "all")
})

test_that(".zapi_format_groups() returns multiple basic groups", {
  groups <- list(
    make_basic_group(),
    make_basic_group()
  )

  groups[[2]]$id <- 1234567
  groups[[2]]$data$name <- "Another group"

  result <- .zapi_format_groups(groups)

  expect_identical(nrow(result), 2L)

  expect_identical(
    result$group_id,
    c("1234567", "123")
  )

  expect_identical(
    result$group_name,
    c("Another group", "GRPNAME")
  )
})

test_that(".zapi_format_groups() returns multiple detailed groups", {
  groups <- list(
    make_detailed_group(),
    make_detailed_group()
  )

  groups[[2]]$id <- 1234567
  groups[[2]]$data$name <- "Another group"
  groups[[2]]$links$self$href <- "https://api.zotero.org/groups/1234567"
  groups[[2]]$links$alternate$href <- "https://www.zotero.org/groups/another"
  groups[[2]]$meta$numItems <- 125
  groups[[2]]$data$type <- "Private"
  groups[[2]]$data$libraryEditing <- "members"
  groups[[2]]$data$libraryReading <- "members"

  result <- .zapi_format_groups(
    groups,
    detailed = TRUE
  )

  expect_identical(nrow(result), 2L)

  expect_identical(
    result$group_id,
    c("1234567", "123")
  )

  expect_identical(
    result$group_name,
    c("Another group", "GRPNAME")
  )

  expect_identical(
    result$num_items,
    c(125L, 754L)
  )

  expect_identical(
    result$group_type,
    c("Private", "PublicClosed")
  )
})

test_that(".zapi_format_groups() returns an empty basic data frame", {
  result <- .zapi_format_groups(list())

  expect_s3_class(result, "data.frame")

  expect_named(
    result,
    c("group_name", "group_id")
  )

  expect_identical(nrow(result), 0L)

  expect_type(result$group_id, "character")
  expect_type(result$group_name, "character")
})

test_that(".zapi_format_groups() returns an empty detailed data frame", {
  result <- .zapi_format_groups(
    list(),
    detailed = TRUE
  )

  expect_s3_class(result, "data.frame")

  expect_named(
    result,
    c(
      "group_name",
      "group_id",
      "zotero_url",
      "last_modified",
      "num_items",
      "group_type",
      "library_editing",
      "library_reading"
    )
  )

  expect_identical(nrow(result), 0L)

  expect_type(result$group_name, "character")
  expect_type(result$group_id, "character")
  expect_type(result$zotero_url, "character")
  expect_type(result$last_modified, "character")
  expect_type(result$num_items, "integer")
  expect_type(result$group_type, "character")
  expect_type(result$library_editing, "character")
  expect_type(result$library_reading, "character")
})

test_that(".zapi_format_groups() converts group IDs to character", {
  groups <- list(
    make_basic_group()
  )

  result <- .zapi_format_groups(groups)

  expect_type(result$group_id, "character")
})


test_that(".zapi_format_groups() converts num_items to integer", {
  groups <- list(
    make_detailed_group()
  )

  groups[[1]]$meta$numItems <- 754.0

  result <- .zapi_format_groups(
    groups,
    detailed = TRUE
  )

  expect_type(result$num_items, "integer")
  expect_identical(result$num_items, 754L)
})

test_that(".zapi_format_groups() orders by group name", {
  groups <- list(
    make_basic_group(),
    make_basic_group(),
    make_basic_group()
  )

  groups[[1]]$id <- 111
  groups[[1]]$data$name <- "Group A"

  groups[[2]]$id <- 222
  groups[[2]]$data$name <- "Group B"

  groups[[3]]$id <- 333
  groups[[3]]$data$name <- "Group C"

  result <- .zapi_format_groups(groups)

  expect_identical(
    result$group_id,
    c("111", "222", "333")
  )

  expect_identical(
    result$group_name,
    c("Group A", "Group B", "Group C")
  )
})


##
## .zapi_format_item_creators()
##

test_that(".zapi_format_item_creators() returns all supported creator roles", {
  result <- .zapi_format_item_creators(list())

  expect_type(result, "character")

  expect_named(
    result,
    unname(.ZOTERO_CREATOR_TYPES)
  )

  expect_length(
    result,
    length(.ZOTERO_CREATOR_TYPES)
  )

  expect_true(
    all(is.na(result))
  )
})


test_that(".zapi_format_item_creators() formats two-field names", {
  creators <- list(
    list(
      creatorType = "author",
      firstName = "Jane",
      lastName = "Doe"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["author"]],
    "Jane, Doe"
  )
})


test_that(".zapi_format_item_creators() formats single-field names", {
  creators <- list(
    list(
      creatorType = "editor",
      name = "Editorial Board"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["editor"]],
    "Editorial Board"
  )
})


test_that(".zapi_format_item_creators() preserves creator order", {
  creators <- list(
    list(
      creatorType = "author",
      firstName = "Jane",
      lastName = "Doe"
    ),
    list(
      creatorType = "author",
      firstName = "Jame",
      lastName = "Smith"
    ),
    list(
      creatorType = "author",
      firstName = "Oscar",
      lastName = "Wilde"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["author"]],
    "Jane, Doe; Jame, Smith; Oscar, Wilde"
  )
})


test_that(".zapi_format_item_creators() separates creator roles", {
  creators <- list(
    list(
      creatorType = "author",
      firstName = "Jane",
      lastName = "Doe"
    ),
    list(
      creatorType = "editor",
      name = "Editorial Board"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["author"]],
    "Jane, Doe"
  )

  expect_identical(
    result[["editor"]],
    "Editorial Board"
  )

  expect_true(
    is.na(result[["book_author"]])
  )
})


test_that(".zapi_format_item_creators() supports snake_case output roles", {
  creators <- list(
    list(
      creatorType = "bookAuthor",
      firstName = "Jane",
      lastName = "Doe"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["book_author"]],
    "Jane, Doe"
  )
})


test_that(".zapi_format_item_creators() ignores unknown creator types", {
  creators <- list(
    list(
      creatorType = "unknownRole",
      firstName = "John",
      lastName = "Smith"
    ),
    list(
      creatorType = "author",
      firstName = "Jane",
      lastName = "Doe"
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_identical(
    result[["author"]],
    "Jane, Doe"
  )

  expect_false(
    "unknownRole" %in% names(result)
  )
})

test_that(".zapi_format_item_creators() ignores creators without names", {
  creators <- list(
    list(
      creatorType = "author",
      firstName = "",
      lastName = ""
    ),
    list(
      creatorType = "author",
      firstName = NA_character_,
      lastName = "Smith"
    ),
    list(
      creatorType = "author",
      name = ""
    )
  )

  result <- .zapi_format_item_creators(creators)

  expect_true(
    is.na(result[["author"]])
  )
})


test_that(".zapi_format_item_creators() preserves the input", {
  creators <- list(
    list(
      creatorType = "author",
      firstName = "Jane",
      lastName = "Doe"
    )
  )

  original_creators <- creators

  .zapi_format_item_creators(creators)

  expect_identical(
    creators,
    original_creators
  )
})


##
## .zapi_format_item_tags()
##

test_that(".zapi_format_item_tags() formats a single tag", {
  tags <- list(
    list(tag = "IPCC")
  )

  result <- .zapi_format_item_tags(tags)

  expect_type(result, "character")
  expect_length(result, 1L)
  expect_identical(result, "IPCC")
})

test_that(".zapi_format_item_tags() concatenates multiple tags", {
  tags <- list(
    list(tag = "IPCC"),
    list(tag = "climate change"),
    list(tag = "biodiversity")
  )

  result <- .zapi_format_item_tags(tags)

  expect_identical(
    result,
    "IPCC; climate change; biodiversity"
  )
})

test_that(".zapi_format_item_tags() preserves tag order", {
  tags <- list(
    list(tag = "third"),
    list(tag = "first"),
    list(tag = "second")
  )

  result <- .zapi_format_item_tags(tags)

  expect_identical(
    result,
    "third; first; second"
  )
})

test_that(".zapi_format_item_tags() returns NA for an empty list", {
  expect_identical(
    .zapi_format_item_tags(list()),
    NA_character_
  )
})

test_that(".zapi_format_item_tags() returns NA for NULL", {
  expect_identical(
    .zapi_format_item_tags(NULL),
    NA_character_
  )
})

test_that(".zapi_format_item_tags() ignores empty tags", {
  tags <- list(
    list(tag = "IPCC"),
    list(tag = ""),
    list(tag = "biodiversity")
  )

  expect_identical(
    .zapi_format_item_tags(tags),
    "IPCC; biodiversity"
  )
})

test_that(".zapi_format_item_tags() ignores missing tags", {
  tags <- list(
    list(tag = "IPCC"),
    list(tag = NA_character_),
    list(tag = "biodiversity")
  )

  expect_identical(
    .zapi_format_item_tags(tags),
    "IPCC; biodiversity"
  )
})

test_that(".zapi_format_item_tags() returns NA when all tags are invalid", {
  tags <- list(
    list(tag = ""),
    list(tag = NA_character_)
  )

  expect_identical(
    .zapi_format_item_tags(tags),
    NA_character_
  )
})

test_that(".zapi_format_item_tags() preserves the input", {
  tags <- list(
    list(tag = "IPCC"),
    list(tag = "biodiversity")
  )

  original_tags <- tags

  .zapi_format_item_tags(tags)

  expect_identical(tags, original_tags)
})


##
## .zapi_format_items()
##

# Helper to construct a minimal valid item
make_format_item <- function(
  key = "ABC123",
  item_type = "journalArticle",
  collections = list()
) {
  list(
    key = key,
    data = list(
      key = key,
      itemType = item_type,
      title = "Document title",
      date = "2024",
      creators = list(),
      tags = list(),
      collections = collections,
      dateAdded = "2024-01-01T10:00:00Z",
      dateModified = "2024-02-01T10:00:00Z"
    )
  )
}

test_that(".zapi_format_items() returns a data frame", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_s3_class(result, "data.frame")
})

test_that(".zapi_format_items() returns all expected columns", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expected_fields <- c(
    unname(.ZOTERO_ITEM_METADATA_FIELDS),
    unname(.ZOTERO_ITEM_FIELDS),
    unname(.ZOTERO_CREATOR_TYPES),
    "tags",
    "collection_key"
  )

  expect_named(result, expected_fields)
})

test_that(".zapi_format_items() returns character columns", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_true(
    all(vapply(result, is.character, logical(1)))
  )
})

test_that(".zapi_format_items() formats metadata fields", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_identical(result$item_key, "ABC123")
  expect_identical(result$item_type, "journalArticle")

  expect_identical(
    result$date_added,
    "2024-01-01T10:00:00Z"
  )

  expect_identical(
    result$date_modified,
    "2024-02-01T10:00:00Z"
  )
})

test_that(".zapi_format_items() formats bibliographic fields", {
  item <- make_format_item()

  item$data$title <- "An example article"
  item$data$abstractNote <- "An abstract"
  item$data$publicationTitle <- "PLOS One"
  item$data$DOI <- "10.1234/example"
  item$data$numPages <- "25"

  result <- .zapi_format_items(list(item))

  expect_identical(result$title, "An example article")
  expect_identical(result$abstract_note, "An abstract")
  expect_identical(result$publication_title, "PLOS One")
  expect_identical(result$doi, "10.1234/example")
  expect_identical(result$num_pages, "25")
})

test_that(".zapi_format_items() returns NA for missing bibliographic fields", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_true(is.na(result$abstract_note))
  expect_true(is.na(result$publication_title))
  expect_true(is.na(result$doi))
  expect_true(is.na(result$isbn))
})

test_that(".zapi_format_items() converts empty strings to NA", {
  item <- make_format_item()

  item$data$title <- ""
  item$data$publisher <- ""

  result <- .zapi_format_items(list(item))

  expect_identical(result$title, NA_character_)
  expect_identical(result$publisher, NA_character_)
})

test_that(".zapi_format_items() formats creators", {
  item <- make_format_item()

  item$data$creators <- list(
    list(
      creatorType = "author",
      firstName = "Nicolas",
      lastName = "Casajus"
    ),
    list(
      creatorType = "author",
      firstName = "Catherine",
      lastName = "Périé"
    ),
    list(
      creatorType = "editor",
      name = "Editorial Board"
    )
  )

  result <- .zapi_format_items(list(item))

  expect_identical(
    result$author,
    "Nicolas, Casajus; Catherine, Périé"
  )

  expect_identical(
    result$editor,
    "Editorial Board"
  )

  expect_identical(
    result$book_author,
    NA_character_
  )
})

test_that(".zapi_format_items() formats tags", {
  item <- make_format_item()

  item$data$tags <- list(
    list(tag = "IPCC"),
    list(tag = "climate change")
  )

  result <- .zapi_format_items(list(item))

  expect_identical(
    result$tags,
    "IPCC; climate change"
  )
})

test_that(".zapi_format_items() returns NA when no tags exist", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_identical(result$tags, NA_character_)
})

test_that(".zapi_format_items() handles items without collections", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_identical(
    result$collection_key,
    NA_character_
  )
})

test_that(".zapi_format_items() preserves collection assignments", {
  item <- make_format_item(
    collections = list("COL001", "COL002")
  )

  result <- .zapi_format_items(list(item))

  expect_equal(nrow(result), 2L)

  expect_identical(
    result$collection_key,
    c("COL001", "COL002")
  )
})

test_that(".zapi_format_items() duplicates rows for collections", {
  item <- make_format_item(
    collections = list("COL001", "COL002")
  )

  item$data$title <- "An example article"

  result <- .zapi_format_items(list(item))

  expect_equal(nrow(result), 2L)

  expect_identical(
    result$title,
    c("An example article", "An example article")
  )

  expect_identical(
    result$item_key,
    c("ABC123", "ABC123")
  )
})

test_that(".zapi_format_items() preserves item order", {
  items <- list(
    make_format_item("ABC123"),
    make_format_item("DEF456"),
    make_format_item("GHI789")
  )

  result <- .zapi_format_items(items)

  expect_identical(
    result$item_key,
    c("ABC123", "DEF456", "GHI789")
  )
})

test_that(".zapi_format_items() preserves item and collection order", {
  items <- list(
    make_format_item(
      "ABC123",
      collections = list("COL001", "COL002")
    ),
    make_format_item(
      "DEF456",
      collections = list("COL003")
    ),
    make_format_item("GHI789")
  )

  result <- .zapi_format_items(items)

  expect_identical(
    result$item_key,
    c("ABC123", "ABC123", "DEF456", "GHI789")
  )

  expect_identical(
    result$collection_key,
    c("COL001", "COL002", "COL003", NA_character_)
  )
})

test_that(".zapi_format_items() excludes notes and attachments", {
  items <- list(
    make_format_item("ABC123", "journalArticle"),
    make_format_item("DEF456", "note"),
    make_format_item("GHI789", "attachment"),
    make_format_item("JKL012", "book")
  )

  result <- .zapi_format_items(items)

  expect_equal(nrow(result), 2L)

  expect_identical(
    result$item_key,
    c("ABC123", "JKL012")
  )
})

test_that(".zapi_format_items() returns an empty data frame (1)", {
  result <- .zapi_format_items(list())

  expected_fields <- c(
    unname(.ZOTERO_ITEM_METADATA_FIELDS),
    unname(.ZOTERO_ITEM_FIELDS),
    unname(.ZOTERO_CREATOR_TYPES),
    "tags",
    "collection_key"
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
  expect_named(result, expected_fields)

  expect_true(
    all(vapply(result, is.character, logical(1)))
  )
})

test_that(".zapi_format_items() returns an empty data frame (2)", {
  items <- list(
    make_format_item("ABC123", "note"),
    make_format_item("DEF456", "attachment")
  )

  result <- .zapi_format_items(items)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
})

test_that(".zapi_format_items() does not add parent collections", {
  item <- make_format_item(
    collections = list("CHILD01")
  )

  result <- .zapi_format_items(list(item))

  expect_equal(nrow(result), 1L)

  expect_identical(
    result$collection_key,
    "CHILD01"
  )
})

test_that(".zapi_format_items() does not add collection metadata columns", {
  result <- .zapi_format_items(
    list(make_format_item())
  )

  expect_false("collection_name" %in% names(result))
  expect_false("collection_path" %in% names(result))
})


##
## .zapi_append_collection_infos()
##

# Helper to construct formatted items
make_collection_items <- function() {
  data.frame(
    item_key = c("ABC123", "ABC123", "DEF456", "GHI789"),
    title = c(
      "Article A",
      "Article A",
      "Book B",
      "Report C"
    ),
    collection_key = c(
      "COL001",
      "COL002",
      NA_character_,
      "COL003"
    ),
    stringsAsFactors = FALSE
  )
}


# Helper to construct collections
make_collection_data <- function() {
  data.frame(
    collection_name = c(
      "Articles",
      "Climate",
      "Reports"
    ),
    collection_key = c(
      "COL001",
      "COL002",
      "COL003"
    ),
    parent_collection_key = c(
      NA_character_,
      "COL001",
      NA_character_
    ),
    collection_path = c(
      "Articles",
      "Articles/Climate",
      "Reports"
    ),
    stringsAsFactors = FALSE
  )
}

test_that(".zapi_append_collection_infos() returns a data frame", {
  result <- .zapi_append_collection_infos(
    make_collection_items(),
    make_collection_data()
  )

  expect_s3_class(result, "data.frame")
})

test_that(".zapi_append_collection_infos() appends collection columns", {
  result <- .zapi_append_collection_infos(
    make_collection_items(),
    make_collection_data()
  )

  expect_true("collection_name" %in% names(result))
  expect_true("collection_path" %in% names(result))
})

test_that(".zapi_append_collection_infos() preserves original columns", {
  items <- make_collection_items()

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_true(
    all(names(items) %in% names(result))
  )

  expect_identical(
    result$item_key,
    items$item_key
  )

  expect_identical(
    result$title,
    items$title
  )

  expect_identical(
    result$collection_key,
    items$collection_key
  )
})

test_that(".zapi_append_collection_infos() matches collection identifiers", {
  result <- .zapi_append_collection_infos(
    make_collection_items(),
    make_collection_data()
  )

  expect_identical(
    result$collection_name,
    c(
      "Articles",
      "Climate",
      NA_character_,
      "Reports"
    )
  )

  expect_identical(
    result$collection_path,
    c(
      "Articles",
      "Articles/Climate",
      NA_character_,
      "Reports"
    )
  )
})

test_that(".zapi_append_collection_infos() preserves row order", {
  items <- make_collection_items()

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_identical(
    result$item_key,
    items$item_key
  )

  expect_identical(
    result$collection_key,
    items$collection_key
  )

  expect_equal(
    nrow(result),
    nrow(items)
  )
})

test_that(".zapi_append_collection_infos() handles missing collection keys", {
  items <- make_collection_items()

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_true(is.na(result$collection_name[3]))
  expect_true(is.na(result$collection_path[3]))
})

test_that(".zapi_append_collection_infos() handles unknown collection keys", {
  items <- data.frame(
    item_key = "ABC123",
    collection_key = "UNKNOWN",
    stringsAsFactors = FALSE
  )

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_identical(
    result$collection_key,
    "UNKNOWN"
  )

  expect_true(is.na(result$collection_name))
  expect_true(is.na(result$collection_path))
})

test_that(".zapi_append_collection_infos() handles empty items", {
  items <- data.frame(
    item_key = character(),
    collection_key = character(),
    stringsAsFactors = FALSE
  )

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)

  expect_type(result$collection_name, "character")
  expect_type(result$collection_path, "character")
})

test_that(".zapi_append_collection_infos() handles empty collections", {
  items <- make_collection_items()

  collections <- data.frame(
    collection_name = character(),
    collection_key = character(),
    parent_collection_key = character(),
    collection_path = character(),
    stringsAsFactors = FALSE
  )

  result <- .zapi_append_collection_infos(
    items,
    collections
  )

  expect_equal(nrow(result), nrow(items))

  expect_true(
    all(is.na(result$collection_name))
  )

  expect_true(
    all(is.na(result$collection_path))
  )
})

test_that(".zapi_append_collection_infos() handles nested collections", {
  items <- data.frame(
    item_key = "ABC123",
    collection_key = "CHILD01",
    stringsAsFactors = FALSE
  )

  collections <- data.frame(
    collection_name = "Child",
    collection_key = "CHILD01",
    parent_collection_key = "PARENT1",
    collection_path = "Parent/Child",
    stringsAsFactors = FALSE
  )

  result <- .zapi_append_collection_infos(
    items,
    collections
  )

  expect_identical(
    result$collection_name,
    "Child"
  )

  expect_identical(
    result$collection_path,
    "Parent/Child"
  )
})

test_that(".zapi_append_collection_infos() handles identical coll. names", {
  items <- data.frame(
    item_key = c("ABC123", "DEF456"),
    collection_key = c("COL001", "COL002"),
    stringsAsFactors = FALSE
  )

  collections <- data.frame(
    collection_name = c("Articles", "Articles"),
    collection_key = c("COL001", "COL002"),
    parent_collection_key = c(NA_character_, NA_character_),
    collection_path = c(
      "Research/Articles",
      "Teaching/Articles"
    ),
    stringsAsFactors = FALSE
  )

  result <- .zapi_append_collection_infos(
    items,
    collections
  )

  expect_identical(
    result$collection_name,
    c("Articles", "Articles")
  )

  expect_identical(
    result$collection_path,
    c(
      "Research/Articles",
      "Teaching/Articles"
    )
  )
})

test_that(".zapi_append_collection_infos() refreshes collection columns", {
  items <- make_collection_items()

  items$collection_name <- "Old name"
  items$collection_path <- "Old path"

  result <- .zapi_append_collection_infos(
    items,
    make_collection_data()
  )

  expect_identical(
    result$collection_name[1:2],
    c("Articles", "Climate")
  )

  expect_identical(
    result$collection_path[1:2],
    c("Articles", "Articles/Climate")
  )
})

test_that(".zapi_append_collection_infos() rejects invalid items", {
  invalid_values <- list(
    NULL,
    TRUE,
    123,
    "items",
    matrix(1:4, nrow = 2)
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_append_collection_infos(
        value,
        make_collection_data()
      ),
      "Argument 'items' must be a data frame"
    )
  }
})

test_that(".zapi_append_collection_infos() rejects missing collection keys", {
  items <- data.frame(
    item_key = "ABC123",
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_append_collection_infos(
      items,
      make_collection_data()
    ),
    "must contain a 'collection_key' column"
  )
})

test_that(".zapi_append_collection_infos() rejects invalid collection keys", {
  items <- data.frame(
    item_key = "ABC123",
    collection_key = 123,
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_append_collection_infos(
      items,
      make_collection_data()
    ),
    "must be a character vector"
  )
})

test_that(".zapi_append_collection_infos() rejects invalid collections", {
  invalid_values <- list(
    NULL,
    TRUE,
    123,
    "collections",
    matrix(1:4, nrow = 2)
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_append_collection_infos(
        make_collection_items(),
        value
      ),
      "Argument 'collections' must be a data frame"
    )
  }
})

test_that(".zapi_append_collection_infos() rejects missing columns", {
  collections <- data.frame(
    collection_key = "COL001",
    collection_name = "Articles",
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_append_collection_infos(
      make_collection_items(),
      collections
    ),
    "collection_path"
  )
})

test_that(".zapi_append_collection_infos() rejects invalid column types", {
  collections <- make_collection_data()

  collections$collection_key <- as.numeric(
    c(1, 2, 3)
  )

  expect_error(
    .zapi_append_collection_infos(
      make_collection_items(),
      collections
    ),
    "must be character vectors"
  )
})
