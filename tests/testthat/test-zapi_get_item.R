##
## zapi_get_item()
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

test_that("zapi_get_item() rejects invalid library IDs", {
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
      zapi_get_item(
        library_id = value,
        scope = "user",
        item_key = "YLM2YQ7F"
      ),
      "library_id"
    )
  }
})

test_that("zapi_get_item() rejects invalid scopes", {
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
      zapi_get_item(
        library_id = "123456",
        scope = value,
        item_key = "YLM2YQ7F"
      ),
      "scope"
    )
  }
})

test_that("zapi_get_item() rejects invalid item keys", {
  invalid_values <- list(
    NULL,
    NA_character_,
    "",
    "ABC",
    "ABCDEFGHI",
    "ABCDEFG!",
    "ABC DEF12",
    c("YLM2YQ7F", "ABCDEFGH"),
    12345678,
    TRUE
  )

  for (value in invalid_values) {
    expect_error(
      zapi_get_item(
        library_id = "6798241",
        scope = "group",
        item_key = value
      ),
      "key"
    )
  }
})

test_that("zapi_get_item() retrieves a bibliographic item", {
  vcr::use_cassette("zapi_get_item-group", {
    result <- zapi_get_item(
      library_id = "6798241",
      scope = "group",
      item_key = "YLM2YQ7F"
    )

    # Check output type
    expect_s3_class(result, "data.frame")

    # Check output columns
    expect_named(
      result,
      expected_item_columns
    )

    # Check that the item was retrieved
    expect_equal(nrow(result), 1L)

    # Check column types
    for (column in expected_item_columns) {
      expect_type(
        result[[column]],
        "character"
      )
    }

    # Check item key
    expect_identical(
      result$item_key,
      "YLM2YQ7F"
    )

    # Check item type
    expect_identical(
      result$item_type,
      "journalArticle"
    )

    # Check that notes and attachments are excluded
    expect_false(
      any(
        result$item_type %in% c("note", "attachment")
      )
    )
  })
})

test_that("zapi_get_item() preserves bibliographic metadata", {
  vcr::use_cassette("zapi_get_item-metadata", {
    result <- zapi_get_item(
      library_id = "6798241",
      scope = "group",
      item_key = "YLM2YQ7F"
    )

    # Check item type
    expect_identical(
      result$item_type,
      "journalArticle"
    )

    # Check title
    expect_identical(
      result$title,
      paste(
        "An Objective Approach to Select Climate Scenarios when",
        "Projecting Species Distribution under Climate Change"
      )
    )

    # Check publication date
    expect_identical(
      result$date,
      "2016"
    )

    # Check DOI
    expect_identical(
      result$doi,
      "10.1371/journal.pone.0152495"
    )

    # Check URL
    expect_identical(
      result$url,
      "https://dx.plos.org/10.1371/journal.pone.0152495"
    )

    # Check creators
    expect_match(
      result$author,
      "Nicolas, Casajus"
    )

    expect_match(
      result$editor,
      "Maura (Gee) Geraldine, Chapman",
      fixed = TRUE
    )

    # Check tags
    expect_identical(
      result$tags,
      "Climate change; IPCC; Projections"
    )
  })
})

test_that("zapi_get_item() retrieves collection information", {
  vcr::use_cassette("zapi_get_item-collections", {
    result <- zapi_get_item(
      library_id = "6798241",
      scope = "group",
      item_key = "YLM2YQ7F"
    )

    # Check collection identifier
    expect_identical(
      result$collection_key,
      "E8Z8IBEV"
    )

    # Check collection name
    expect_identical(
      result$collection_name,
      "Climate"
    )

    # Check collection path
    expect_identical(
      result$collection_path,
      "Climate"
    )
  })
})

test_that("zapi_get_item() supports group libraries", {
  vcr::use_cassette("zapi_get_item-group-library", {
    result <- zapi_get_item(
      library_id = "6798241",
      scope = "group",
      item_key = "YLM2YQ7F"
    )

    expect_s3_class(result, "data.frame")

    expect_identical(
      result$item_key,
      "YLM2YQ7F"
    )
  })
})
