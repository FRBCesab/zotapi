##
## zapi_get_collections()
##

test_that("zapi_get_collections() retrieves user collections", {
  vcr::use_cassette("zapi_get_collections-user", {
    result <- zapi_get_collections(
      library_id = Sys.getenv("ZOTERO_USER_ID"),
      scope = "user"
    )

    # Check output type
    expect_s3_class(result, "data.frame")

    # Check output columns
    expect_named(
      result,
      c(
        "collection_name",
        "collection_key",
        "parent_collection_key",
        "collection_path"
      )
    )

    # Check column types
    expect_type(result$collection_key, "character")
    expect_type(result$collection_name, "character")
    expect_type(result$parent_collection_key, "character")
    expect_type(result$collection_path, "character")

    # Check that collections were retrieved
    expect_gt(nrow(result), 0L)

    # Check that collection keys are unique
    expect_identical(
      anyDuplicated(result$collection_key),
      0L
    )

    # Check that collection paths are not missing
    expect_false(
      anyNA(result$collection_path)
    )

    # Check alphabetical sorting by collection path
    expect_identical(
      result$collection_path,
      sort(result$collection_path)
    )
  })
})

test_that("zapi_get_collections() retrieves nested subcollections", {
  vcr::use_cassette("zapi_get_collections-nested", {
    result <- zapi_get_collections(
      library_id = Sys.getenv("ZOTERO_USER_ID"),
      scope = "user"
    )

    # Check parent collection
    parent <- result[
      result$collection_key == "5JMSHQJG",
    ]

    expect_equal(nrow(parent), 1L)

    expect_identical(
      parent$collection_name,
      "zotapi"
    )

    expect_identical(
      parent$parent_collection_key,
      NA_character_
    )

    expect_identical(
      parent$collection_path,
      "zotapi"
    )

    # Check first subcollection
    child_a <- result[
      result$collection_key == "48VPHJWQ",
    ]

    expect_equal(nrow(child_a), 1L)

    expect_identical(
      child_a$collection_name,
      "zotapi-sub-a"
    )

    expect_identical(
      child_a$parent_collection_key,
      "5JMSHQJG"
    )

    expect_identical(
      child_a$collection_path,
      "zotapi/zotapi-sub-a"
    )

    # Check second subcollection
    child_b <- result[
      result$collection_key == "SDIK9HJ2",
    ]

    expect_equal(nrow(child_b), 1L)

    expect_identical(
      child_b$collection_name,
      "zotapi-sub-b"
    )

    expect_identical(
      child_b$parent_collection_key,
      "5JMSHQJG"
    )

    expect_identical(
      child_b$collection_path,
      "zotapi/zotapi-sub-b"
    )
  })
})

test_that("zapi_get_collections() retrieves top-level collections", {
  vcr::use_cassette("zapi_get_collections-top-level", {
    result <- zapi_get_collections(
      library_id = Sys.getenv("ZOTERO_USER_ID"),
      scope = "user"
    )

    # Check the "Me" collection
    collection <- result[
      result$collection_key == "ZJEIJ9UL",
    ]

    expect_equal(nrow(collection), 1L)

    expect_identical(
      collection$collection_name,
      "Me"
    )

    expect_identical(
      collection$parent_collection_key,
      NA_character_
    )

    expect_identical(
      collection$collection_path,
      "Me"
    )
  })
})
