#' Build the HTTP User-Agent Header
#'
#' Constructs a User-Agent string identifying the `zotapi` package and the R
#' version currently in use.
#'
#' @return A character string containing the package name, package version and
#' R version.
#'
#' @noRd

.zapi_build_user_agent <- function() {
  package_version <- utils::packageVersion("zotapi")

  r_version <- getRversion()

  paste0(
    "zotapi/",
    package_version,
    " (R ",
    r_version,
    ")"
  )
}
