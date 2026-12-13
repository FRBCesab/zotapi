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
