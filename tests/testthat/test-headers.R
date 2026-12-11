##
## .zapi_build_user_agent()
##

test_that(".zapi_build_user_agent() returned a character string", {
  user_agent <- .zapi_build_user_agent()

  expect_type(user_agent, "character")
  expect_length(user_agent, 1L)
  expect_false(is.na(user_agent))
})

test_that(".zapi_build_user_agent() returns the package name", {
  user_agent <- .zapi_build_user_agent()

  expect_match(user_agent, "^zotapi/")
})

test_that(".zapi_build_user_agent() contains the installed package version", {
  user_agent <- .zapi_build_user_agent()

  package_version <- utils::packageVersion("zotapi")

  expect_match(
    user_agent,
    paste0(
      "^zotapi/",
      package_version
    )
  )
})

test_that(".zapi_build_user_agent() contains the current R version", {
  user_agent <- .zapi_build_user_agent()

  r_version <- getRversion()

  expect_match(
    user_agent,
    paste0(
      "\\(R ",
      r_version,
      "\\)$"
    )
  )
})

test_that(".zapi_build_user_agent() follows the expected format", {
  user_agent <- .zapi_build_user_agent()

  expect_match(
    user_agent,
    paste0(
      "^zotapi/",
      "[0-9]+\\.[0-9]+\\.[0-9]+(\\.[0-9]+)? ",
      "\\(R [0-9]+\\.[0-9]+\\.[0-9]+\\)$"
    )
  )
})
