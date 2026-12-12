##
## zapi_get_groups()
##

test_that("zapi_get_groups() retrieves basic group information", {
  vcr::use_cassette("zapi_get_groups-basic", {
    result <- zapi_get_groups(
      user_id = Sys.getenv("ZOTERO_USER_ID")
    )

    expect_s3_class(result, "data.frame")

    expect_identical(
      names(result),
      c("group_id", "group_name")
    )

    expect_gt(nrow(result), 0L)

    expect_type(result$group_id, "character")
    expect_type(result$group_name, "character")

    expect_true(
      all(nzchar(result$group_id))
    )

    expect_true(
      all(nzchar(result$group_name))
    )
  })
})

test_that("zapi_get_groups() retrieves detailed group information", {
  vcr::use_cassette("zapi_get_groups-detailed", {
    result <- zapi_get_groups(
      user_id = Sys.getenv("ZOTERO_USER_ID"),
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

    expect_gt(nrow(result), 0L)

    expect_type(result$group_id, "character")
    expect_type(result$group_name, "character")
    expect_type(result$self_url, "character")
    expect_type(result$alternate_url, "character")
    expect_type(result$last_modified, "character")
    expect_type(result$num_items, "integer")
    expect_type(result$group_type, "character")
    expect_type(result$library_editing, "character")
    expect_type(result$library_reading, "character")

    expect_true(
      all(nzchar(result$group_id))
    )

    expect_true(
      all(nzchar(result$group_name))
    )

    expect_true(
      all(nzchar(result$self_url))
    )

    expect_true(
      all(nzchar(result$alternate_url))
    )

    expect_true(
      all(!is.na(result$num_items))
    )
  })
})

test_that("zapi_get_groups() accepts numeric user IDs", {
  vcr::use_cassette("zapi_get_groups-numeric-id", {
    result <- zapi_get_groups(
      user_id = as.numeric(Sys.getenv("ZOTERO_USER_ID"))
    )

    expect_s3_class(result, "data.frame")

    expect_identical(
      names(result),
      c("group_id", "group_name")
    )
  })
})

test_that("zapi_get_groups() returns consistent basic and detailed results", {
  vcr::use_cassette("zapi_get_groups-consistency", {
    detailed_result <- zapi_get_groups(
      user_id = Sys.getenv("ZOTERO_USER_ID"),
      detailed = TRUE
    )

    basic_result <- zapi_get_groups(
      user_id = Sys.getenv("ZOTERO_USER_ID"),
      detailed = FALSE
    )

    expect_identical(
      basic_result$group_id,
      detailed_result$group_id
    )

    expect_identical(
      basic_result$group_name,
      detailed_result$group_name
    )
  })
})
