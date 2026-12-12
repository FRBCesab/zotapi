##
## .zapi_validate_groups()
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

test_that(".zapi_validate_groups() accepts valid basic groups", {
  groups <- list(
    make_basic_group()
  )

  expect_invisible(
    .zapi_validate_groups(groups)
  )
})

test_that(".zapi_validate_groups() accepts multiple basic groups", {
  groups <- list(
    make_basic_group(),
    make_basic_group()
  )

  groups[[2]]$id <- 1234567
  groups[[2]]$data$name <- "Another group"

  expect_invisible(
    .zapi_validate_groups(groups)
  )
})

test_that(".zapi_validate_groups() accepts valid detailed groups", {
  groups <- list(
    make_detailed_group()
  )

  expect_invisible(
    .zapi_validate_groups(
      groups,
      detailed = TRUE
    )
  )
})

test_that(".zapi_validate_groups() accepts empty results", {
  expect_invisible(
    .zapi_validate_groups(list())
  )

  expect_invisible(
    .zapi_validate_groups(
      list(),
      detailed = TRUE
    )
  )
})


test_that(".zapi_validate_groups() does not require all fields if !detailed", {
  groups <- list(
    make_basic_group()
  )

  expect_invisible(
    .zapi_validate_groups(
      groups,
      detailed = FALSE
    )
  )
})

test_that(".zapi_validate_groups() fails with invalid basic groups", {
  invalid_groups <- list(
    list(),
    "invalid",
    123,
    list(
      id = "123",
      data = list(name = "GRPNAME")
    ),
    list(
      id = NA_real_,
      data = list(name = "GRPNAME")
    ),
    list(
      id = Inf,
      data = list(name = "GRPNAME")
    ),
    list(
      id = 123,
      data = list()
    ),
    list(
      id = 123,
      data = list(name = NA_character_)
    ),
    list(
      id = 123,
      data = list(name = 123)
    ),
    list(
      id = c(123, 4784006),
      data = list(name = "GRPNAME")
    ),
    list(
      id = 123,
      data = list(name = c("GRPNAME", "Another group"))
    )
  )

  for (group in invalid_groups) {
    expect_error(
      .zapi_validate_groups(list(group)),
      "Unexpected Zotero API response structure for groups"
    )
  }
})

test_that(".zapi_validate_groups() fails with invalid detailed groups", {
  valid_group <- make_detailed_group()

  # Missing links
  group <- valid_group
  group$links <- NULL

  # Missing self URL
  invalid_groups <- list(group)

  group <- valid_group
  group$links$self <- NULL
  invalid_groups[[2]] <- group

  # Invalid self URL
  group <- valid_group
  group$links$self$href <- 123
  invalid_groups[[3]] <- group

  # Missing alternate URL
  group <- valid_group
  group$links$alternate <- NULL
  invalid_groups[[4]] <- group

  # Invalid alternate URL
  group <- valid_group
  group$links$alternate$href <- NA_character_
  invalid_groups[[5]] <- group

  # Missing metadata
  group <- valid_group
  group$meta <- NULL
  invalid_groups[[6]] <- group

  # Invalid lastModified
  group <- valid_group
  group$meta$lastModified <- 123
  invalid_groups[[7]] <- group

  # Invalid numItems
  group <- valid_group
  group$meta$numItems <- NA_real_
  invalid_groups[[8]] <- group

  # Invalid group type
  group <- valid_group
  group$data$type <- 123
  invalid_groups[[9]] <- group

  # Invalid library editing
  group <- valid_group
  group$data$libraryEditing <- NA_character_
  invalid_groups[[10]] <- group

  # Invalid library reading
  group <- valid_group
  group$data$libraryReading <- 123
  invalid_groups[[11]] <- group

  for (group in invalid_groups) {
    expect_error(
      .zapi_validate_groups(
        list(group),
        detailed = TRUE
      ),
      "Unexpected Zotero API response structure for groups"
    )
  }
})

test_that(".zapi_validate_groups() fails if one group is invalid", {
  groups <- list(
    make_basic_group(),
    list(id = 123)
  )

  expect_error(
    .zapi_validate_groups(groups),
    "Unexpected Zotero API response structure for groups"
  )
})

test_that(".zapi_validate_groups() validates every detailed group", {
  groups <- list(
    make_detailed_group(),
    make_detailed_group()
  )

  groups[[2]]$meta$numItems <- NA_real_

  expect_error(
    .zapi_validate_groups(
      groups,
      detailed = TRUE
    ),
    "Unexpected Zotero API response structure for groups"
  )
})


##
## .zapi_validate_collections()
##

test_that(".zapi_validate_collections() accepts valid collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})

test_that(".zapi_validate_collections() accepts empty collections", {
  expect_invisible(
    .zapi_validate_collections(list())
  )
})

test_that(".zapi_validate_collections() rejects invalid input types", {
  invalid_inputs <- list(
    NULL,
    "collections",
    123,
    TRUE,
    data.frame(key = "AAAA1111")
  )

  for (input in invalid_inputs) {
    expect_error(
      .zapi_validate_collections(input),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid structures", {
  invalid_collections <- list(
    NULL,
    "collection",
    123,
    list(),
    list(key = "AAAA1111"),
    list(
      key = "AAAA1111",
      data = NULL
    )
  )

  for (collection in invalid_collections) {
    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid collection keys", {
  invalid_keys <- list(
    NULL,
    NA_character_,
    "",
    c("AAAA1111", "BBBB2222"),
    123,
    TRUE
  )

  for (key in invalid_keys) {
    collection <- list(
      key = key,
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid data keys", {
  invalid_keys <- list(
    NULL,
    NA_character_,
    "",
    c("AAAA1111", "BBBB2222"),
    123,
    TRUE
  )

  for (key in invalid_keys) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = key,
        name = "Ecology",
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects mismatched collection keys", {
  collection <- list(
    key = "AAAA1111",
    data = list(
      key = "BBBB2222",
      name = "Ecology",
      parentCollection = FALSE
    )
  )

  expect_error(
    .zapi_validate_collections(list(collection)),
    "Unexpected Zotero API response structure"
  )
})

test_that(".zapi_validate_collections() rejects invalid collection names", {
  invalid_names <- list(
    NULL,
    NA_character_,
    123,
    TRUE,
    c("Ecology", "Climate change")
  )

  for (name in invalid_names) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = name,
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid parent identifiers", {
  invalid_parents <- list(
    NULL,
    NA_character_,
    "",
    123,
    TRUE,
    c("AAAA1111", "BBBB2222"),
    NA,
    c(TRUE, FALSE)
  )

  for (parent in invalid_parents) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = parent
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects duplicate collection keys", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Climate change",
        parentCollection = FALSE
      )
    )
  )

  expect_error(
    .zapi_validate_collections(collections),
    "Duplicate collection keys"
  )
})

test_that(".zapi_validate_collections() rejects missing parent collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Field studies",
        parentCollection = "BBBB2222"
      )
    )
  )

  expect_error(
    .zapi_validate_collections(collections),
    "parent collections are missing"
  )
})

test_that(".zapi_validate_collections() accepts multiple top-level coll.", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Climate change",
        parentCollection = FALSE
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})

test_that(".zapi_validate_collections() accepts children before parents", {
  collections <- list(
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})


##
## .zapi_format_collections()
##

test_that(".zapi_format_collections() formats valid collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  expected <- data.frame(
    collection_name = c("Ecology", "Field studies"),
    collection_key = c("AAAA1111", "BBBB2222"),
    parent_collection_key = c(NA_character_, "AAAA1111"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_format_collections(collections)

  expect_identical(result, expected)
})

test_that(".zapi_format_collections() handles top-level collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$parent_collection_key,
    NA_character_
  )
})

test_that(".zapi_format_collections() handles nested collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    ),
    list(
      key = "CCCC3333",
      data = list(
        key = "CCCC3333",
        name = "Sampling",
        parentCollection = "BBBB2222"
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$parent_collection_key,
    c(NA_character_, "AAAA1111", "BBBB2222")
  )
})

test_that(".zapi_format_collections() handles empty collections", {
  result <- .zapi_format_collections(list())

  expected <- data.frame(
    collection_name = character(),
    collection_key = character(),
    parent_collection_key = character(),
    stringsAsFactors = FALSE
  )

  expect_identical(result, expected)
})

test_that(".zapi_format_collections() returns the expected columns", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_named(
    result,
    c(
      "collection_name",
      "collection_key",
      "parent_collection_key"
    )
  )
})

test_that(".zapi_format_collections() returns character columns", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_true(
    all(vapply(result, is.character, logical(1)))
  )
})

test_that(".zapi_format_collections() preserves input order", {
  collections <- list(
    list(
      key = "CCCC3333",
      data = list(
        key = "CCCC3333",
        name = "Sampling",
        parentCollection = "BBBB2222"
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$collection_key,
    c("CCCC3333", "AAAA1111", "BBBB2222")
  )
})
