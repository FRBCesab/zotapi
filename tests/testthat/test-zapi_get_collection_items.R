##
## zapi_get_collection_items()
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

test_that("zapi_get_collection_items() rejects invalid library IDs", {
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
      zapi_get_collection_items(
        library_id = value,
        scope = "user",
        collection_key = "4GPAGJSZ"
      ),
      "library_id"
    )
  }
})

test_that("zapi_get_collection_items() rejects invalid scopes", {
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
      zapi_get_collection_items(
        library_id = "6798241",
        scope = value,
        collection_key = "4GPAGJSZ"
      ),
      "scope"
    )
  }
})

test_that("zapi_get_collection_items() rejects invalid collection keys", {
  invalid_values <- list(
    NULL,
    NA_character_,
    "",
    "ABC",
    "ABCDEFGHI",
    "ABCDEFG!",
    "ABC DEF12",
    c("4GPAGJSZ", "E8Z8IBEV"),
    12345678,
    TRUE
  )

  for (value in invalid_values) {
    expect_error(
      zapi_get_collection_items(
        library_id = "6798241",
        scope = "group",
        collection_key = value
      ),
      "key"
    )
  }
})

test_that("zapi_get_collection_items() retrieves collection items", {
  vcr::use_cassette("zapi_get_collection_items-group", {
    result <- zapi_get_collection_items(
      library_id = "6798241",
      scope = "group",
      collection_key = "4GPAGJSZ"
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

    # Check that notes and attachments are excluded
    expect_false(
      any(
        result$item_type %in% c("note", "attachment")
      )
    )

    # Check that all rows belong to the requested collection
    expect_true(
      all(result$collection_key == "4GPAGJSZ")
    )
  })
})

test_that("zapi_get_collection_items() retains only requested collection", {
  vcr::use_cassette("zapi_get_collection_items-multiple-collections", {
    result <- zapi_get_collection_items(
      library_id = "6798241",
      scope = "group",
      collection_key = "4GPAGJSZ"
    )

    # Check that the item assigned to multiple collections
    # appears only once
    item <- result[
      result$item_key == "FJQYX6EU",
      ,
      drop = FALSE
    ]

    expect_equal(nrow(item), 1L)

    # Check collection identifier
    expect_identical(
      item$collection_key,
      "4GPAGJSZ"
    )

    # Check collection name
    expect_identical(
      item$collection_name,
      "General"
    )

    # Check collection path
    expect_identical(
      item$collection_path,
      "Biodiversity/General"
    )

    # Check that all returned rows belong to the requested collection
    expect_true(
      all(result$collection_key == "4GPAGJSZ")
    )

    # Check that bibliographic information is preserved
    expect_identical(
      item$item_type,
      "journalArticle"
    )

    expect_identical(
      item$title,
      paste(
        "Our house is burning: Discrepancy in climate change vs.",
        "biodiversity coverage in the media as compared to scientific",
        "literature"
      )
    )
  })
})

test_that("zapi_get_collection_items() preserves bibliographic metadata", {
  vcr::use_cassette("zapi_get_collection_items-metadata", {
    result <- zapi_get_collection_items(
      library_id = "6798241",
      scope = "group",
      collection_key = "4GPAGJSZ"
    )

    # Retrieve the known journal article
    article <- result[
      result$item_key == "FJQYX6EU",
      ,
      drop = FALSE
    ]

    expect_equal(nrow(article), 1L)

    # Check item type
    expect_identical(
      article$item_type,
      "journalArticle"
    )

    # Check title
    expect_identical(
      article$title,
      paste(
        "Our house is burning: Discrepancy in climate change vs.",
        "biodiversity coverage in the media as compared to scientific",
        "literature"
      )
    )

    # Check publication year
    expect_identical(
      article$date,
      "2018"
    )

    # Check DOI
    expect_identical(
      article$doi,
      "10.3389/fevo.2017.00175"
    )

    # Check creators
    expect_match(
      article$author,
      "Pierre, Legagneux"
    )

    expect_match(
      article$author,
      "Dominique, Gravel"
    )
  })
})

test_that("zapi_get_collection_items() retains items without coll duplicates", {
  vcr::use_cassette("zapi_get_collection_items-single-assignment", {
    result <- zapi_get_collection_items(
      library_id = "6798241",
      scope = "group",
      collection_key = "4GPAGJSZ"
    )

    # Retrieve the known book
    item <- result[
      result$item_key == "P5CZATRM",
      ,
      drop = FALSE
    ]

    expect_equal(nrow(item), 1L)

    # Check collection assignment
    expect_identical(
      item$collection_key,
      "4GPAGJSZ"
    )

    expect_identical(
      item$collection_name,
      "General"
    )

    expect_identical(
      item$collection_path,
      "Biodiversity/General"
    )

    # Check bibliographic metadata
    expect_identical(
      item$item_type,
      "book"
    )

    expect_identical(
      item$date,
      "2014"
    )
  })
})


test_that("zapi_get_collection_items() propagates HTTP 404 errors", {
  vcr::use_cassette("zapi_get_collection_items-not-found", {
    expect_error(
      zapi_get_collection_items(
        library_id = "6798241",
        scope = "group",
        collection_key = "ZZZZZZZZ"
      )
    )
  })
})
