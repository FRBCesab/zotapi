##
## zapi_get_items()
##

# Expected output columns
expected_item_columns <- c(
  "item_key",
  "item_type",
  "date_added",
  "date_modified",
  "title",
  "date",
  "abstract_note",
  "publication_title",
  "book_title",
  "publisher",
  "place",
  "volume",
  "issue",
  "edition",
  "pages",
  "num_pages",
  "doi",
  "url",
  "isbn",
  "issn",
  "pmid",
  "pmcid",
  "archive_id",
  "citation_key",
  "archive_location",
  "author",
  "editor",
  "book_author",
  "tags",
  "collection_key",
  "collection_name",
  "collection_path"
)

test_that("zapi_get_items() rejects invalid library IDs", {
  invalid_values <- list(
    NA_character_,
    "",
    "abc",
    "0",
    -1,
    TRUE,
    c("123", "456")
  )

  for (value in invalid_values) {
    expect_error(
      zapi_get_items(
        library_id = value,
        scope = "user"
      ),
      "library_id"
    )
  }
})

test_that("zapi_get_items() rejects invalid scopes", {
  invalid_values <- list(
    NA_character_,
    "",
    "users",
    "groups",
    "USER",
    "GROUP",
    1,
    TRUE,
    c("user", "group")
  )

  for (value in invalid_values) {
    expect_error(
      zapi_get_items(
        library_id = "123456",
        scope = value
      ),
      "scope"
    )
  }
})

test_that("zapi_get_items() retrieves library items", {
  vcr::use_cassette("zapi_get_items-group", {
    result <- zapi_get_items(
      library_id = "6798241",
      scope = "group"
    )

    # Check output type
    expect_s3_class(result, "data.frame")

    # Check output columns
    expect_named(
      result,
      expected_item_columns
    )

    # Check that items were retrieved
    expect_gt(nrow(result), 0L)

    # Check column types
    for (column in expected_item_columns) {
      expect_type(
        result[[column]],
        "character"
      )
    }

    # Check item keys are not missing
    expect_false(
      anyNA(result$item_key)
    )

    # Check item types are not missing
    expect_false(
      anyNA(result$item_type)
    )

    # Check titles are character values
    expect_type(result$title, "character")

    # Check bibliographic fields
    expect_type(result$date, "character")

    # Check collection fields
    expect_type(result$collection_key, "character")
    expect_type(result$collection_name, "character")
    expect_type(result$collection_path, "character")

    # Check that notes and attachments are excluded
    expect_false(
      any(
        result$item_type %in% c("note", "attachment")
      )
    )
  })
})

test_that("zapi_get_items() duplicates items assigned to multiple coll.", {
  vcr::use_cassette("zapi_get_items-multiple-collections", {
    result <- zapi_get_items(
      library_id = "6798241",
      scope = "group"
    )

    # Check the article assigned to three collections
    item <- result[
      result$item_key == "FJQYX6EU",
    ]

    expect_equal(nrow(item), 2L)

    # Check collection identifiers
    expect_setequal(
      item$collection_key,
      c("4GPAGJSZ", "E8Z8IBEV")
    )

    # Check that collection names are preserved
    expect_setequal(
      item$collection_name,
      c("General", "Climate")
    )

    # Check that collection paths are preserved
    expect_setequal(
      item$collection_path,
      c(
        "Biodiversity/General",
        "Climate"
      )
    )

    # Check that bibliographic information is identical
    # across duplicated rows
    bibliographic_columns <- setdiff(
      names(item),
      c(
        "collection_key",
        "collection_name",
        "collection_path"
      )
    )

    for (column in bibliographic_columns) {
      expect_equal(
        length(unique(item[[column]])),
        1L,
        info = paste("Column:", column)
      )
    }
  })
})

test_that("zapi_get_items() retains items without collections", {
  vcr::use_cassette("zapi_get_items-no-collections", {
    result <- zapi_get_items(
      library_id = "6069364",
      scope = "group"
    )

    # Check that items are retained
    expect_gt(nrow(result), 0L)

    # Check collection fields
    expect_true(
      all(is.na(result$collection_key))
    )

    expect_true(
      all(is.na(result$collection_name))
    )

    expect_true(
      all(is.na(result$collection_path))
    )
  })
})

test_that("zapi_get_items() preserves bibliographic metadata", {
  vcr::use_cassette("zapi_get_items-metadata", {
    result <- zapi_get_items(
      library_id = "6798241",
      scope = "group"
    )

    # Check journal article
    article <- result[
      result$item_key == "YLM2YQ7F",
    ]

    expect_gt(nrow(article), 0L)

    expect_true(
      all(article$item_type == "journalArticle")
    )

    expect_true(
      all(
        article$title ==
          paste(
            "An Objective Approach to Select Climate Scenarios when",
            "Projecting Species Distribution under Climate Change"
          )
      )
    )

    expect_true(
      all(article$date == "2016")
    )

    expect_true(
      all(
        article$doi == "10.1371/journal.pone.0152495"
      )
    )

    # Check creators
    expect_true(
      all(grepl("Nicolas, Casajus", article$author, fixed = TRUE))
    )

    # Check tags
    expect_true(
      all(
        article$tags == "Climate change; IPCC; Projections"
      )
    )
  })
})
