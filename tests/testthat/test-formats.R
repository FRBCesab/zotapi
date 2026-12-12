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

  expect_identical(
    names(result),
    c("group_id", "group_name")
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

  expect_identical(
    names(result),
    c(
      "group_id",
      "group_name",
      "self_url",
      "alternate_url",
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
    result$self_url,
    "https://api.zotero.org/groups/123"
  )

  expect_identical(
    result$alternate_url,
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
    c("123", "1234567")
  )

  expect_identical(
    result$group_name,
    c("GRPNAME", "Another group")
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
    c("123", "1234567")
  )

  expect_identical(
    result$group_name,
    c("GRPNAME", "Another group")
  )

  expect_identical(
    result$num_items,
    c(754L, 125L)
  )

  expect_identical(
    result$group_type,
    c("PublicClosed", "Private")
  )
})

test_that(".zapi_format_groups() returns an empty basic data frame", {
  result <- .zapi_format_groups(list())

  expect_s3_class(result, "data.frame")

  expect_identical(
    names(result),
    c("group_id", "group_name")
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

  expect_identical(
    names(result),
    c(
      "group_id",
      "group_name",
      "self_url",
      "alternate_url",
      "last_modified",
      "num_items",
      "group_type",
      "library_editing",
      "library_reading"
    )
  )

  expect_identical(nrow(result), 0L)

  expect_type(result$group_id, "character")
  expect_type(result$group_name, "character")
  expect_type(result$self_url, "character")
  expect_type(result$alternate_url, "character")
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

test_that(".zapi_format_groups() preserves group order", {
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
