# The validators call assertr::is_uniq() inside data.validator::validate_if().
# That expression is evaluated where only attached packages are visible, so a
# bare is_uniq() is found only after library(assertr). These tests run the
# country list validator the way a script does, without assertr attached.
#
# devtools::test() and pkgload::load_all() put the package's imports on the
# search path, so a bare call passes there. The first test fails on a bare
# call only against the installed package (R CMD check, or
# testthat::test_file(load_package = "installed")).

valid_country_list <- function() {
  data.table::data.table(
    country_code      = c("COL", "KEN"),
    country_name      = c("Colombia", "Kenya"),
    region            = c("Latin America & Caribbean", "Sub-Saharan Africa"),
    region_code       = c("LCN", "SSF"),
    africa_split      = c(NA, "Eastern and Southern Africa"),
    africa_split_code = c(NA, "AFE"),
    regionpcn         = c("Latin America & Caribbean", "Sub-Saharan Africa"),
    regionpcn_code    = c("LAC", "SSA"),
    world             = c("World", "World"),
    world_code        = c("WLD", "WLD")
  )
}

test_that("cl_validate_raw() accepts unique keys without assertr attached", {
  skip_if("package:assertr" %in% search(), "assertr is attached")

  expect_no_error(cl_validate_raw(valid_country_list(), detail = FALSE))
})

test_that("cl_validate_raw() still rejects a duplicated country code", {
  skip_if("package:assertr" %in% search(), "assertr is attached")
  duplicated_list <- rbind(valid_country_list(), valid_country_list()[1L])

  expect_error(
    cl_validate_raw(duplicated_list, detail = FALSE),
    "no duplicate records in key variables"
  )
})
