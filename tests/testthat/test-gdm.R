# helper: valid raw gdm data ----------------------------------------------

make_gdm_raw <- function(...) {
  dt <- data.table::data.table(
    Region               = c("EAP", "ECA"),
    countryName          = c("Country A", "Country B"),
    CountryCode          = c("AAA", "BBB"),
    Coverage             = c("National", "Urban"),
    SurveyTime           = c(2010.5, 2011.5),
    CPI_Time             = c(2010.5, 2011.5),
    DataType             = c("x", "Y"),
    SurveyMean_LCU       = c(1000.0, 2000.0),
    currency             = c(1.0, 2.0),
    source               = c("source1", "source2"),
    SurveyID             = c("AAA_2010", "BBB_2011"),
    SurveyMean_PPP       = c(500.0, 1000.0),
    DistributionFileName = c("AAA_2010.T01", "BBB_2011.T02"),
    Comment              = c(FALSE, FALSE)
  )
  modifyList(dt, list(...))
}

# helper: valid output gdm data -------------------------------------------

make_gdm_output <- function(...) {
  dt <- data.table::data.table(
    survey_id        = c("AAA_2010_SURV", "BBB_2011_SURV"),
    country_code     = c("AAA", "BBB"),
    year             = c(2010L, 2011L),
    survey_year      = c(2010.5, 2011.5),
    welfare_type     = c("consumption", "income"),
    survey_mean_lcu  = c(1000.0, 2000.0),
    distribution_type = c("group", "aggregate"),
    gd_type          = c("T01", "T02"),
    reporting_level  = c("national", "urban"),
    pcn_source_file  = c("AAA_2010.T01", "BBB_2011.T02"),
    pcn_survey_id    = c("AAA_2010", "BBB_2011")
  )
  modifyList(dt, list(...))
}

# gdm_validate_raw() ------------------------------------------------------

test_that("gdm_validate_raw() errors when Region has invalid value", {
  bad <- make_gdm_raw(Region = c("EAP", "INVALID"))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when Coverage has invalid value", {
  bad <- make_gdm_raw(Coverage = c("National", "Invalid"))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when DataType has invalid value", {
  bad <- make_gdm_raw(DataType = c("x", "INVALID"))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when CountryCode is NA", {
  bad <- make_gdm_raw(CountryCode = c("AAA", NA_character_))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when Coverage is NA", {
  bad <- make_gdm_raw(Coverage = c("National", NA_character_))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when SurveyTime is NA", {
  bad <- make_gdm_raw(SurveyTime = c(2010.5, NA_real_))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when SurveyTime is not numeric", {
  bad <- make_gdm_raw(SurveyTime = c("2010", "2011"))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when SurveyMean_LCU is not numeric", {
  bad <- make_gdm_raw(SurveyMean_LCU = c("a", "b"))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors on duplicate key values", {
  bad <- make_gdm_raw(
    CountryCode = c("AAA", "AAA"),
    Coverage    = c("National", "National"),
    SurveyTime  = c(2010.5, 2010.5),
    DataType    = c("x", "x")
  )
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when Comment is not logical", {
  bad <- make_gdm_raw(Comment = c(1, 0))
  expect_error(gdm_validate_raw(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_raw() errors when data is NULL", {
  expect_error(gdm_validate_raw(gdm = NULL, detail = FALSE))
})

# gdm_validate_output() ---------------------------------------------------

test_that("gdm_validate_output() errors when welfare_type has invalid value", {
  bad <- make_gdm_output(welfare_type = c("consumption", "invalid"))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when distribution_type has invalid value", {
  bad <- make_gdm_output(distribution_type = c("group", "invalid"))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when reporting_level has invalid value", {
  bad <- make_gdm_output(reporting_level = c("national", "invalid"))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when country_code is NA", {
  bad <- make_gdm_output(country_code = c("AAA", NA_character_))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when year is NA", {
  bad <- make_gdm_output(year = c(2010L, NA_integer_))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when reporting_level is NA", {
  bad <- make_gdm_output(reporting_level = c("national", NA_character_))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when year is not integer", {
  bad <- make_gdm_output(year = c(2010.5, 2011.5))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when survey_mean_lcu is not numeric", {
  bad <- make_gdm_output(survey_mean_lcu = c("a", "b"))
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors on duplicate key values", {
  bad <- make_gdm_output(
    country_code    = c("AAA", "AAA"),
    year            = c(2010L, 2010L),
    reporting_level = c("national", "national"),
    welfare_type    = c("consumption", "consumption")
  )
  expect_error(gdm_validate_output(gdm = bad, detail = FALSE))
})

test_that("gdm_validate_output() errors when data is NULL", {
  expect_error(gdm_validate_output(gdm = NULL, detail = FALSE))
})

# aux_gdm() / aux_gdm_update() --------------------------------------------

test_that("aux_gdm() requires GitHub and filesystem access", {
  skip("requires GitHub and filesystem access")
})

# gdm_inventory_path() -----------------------------------------------------

test_that("gdm_inventory_path() follows the pipeline folder in use", {
  withr::local_options(pipfun.main_dir = "/Volumes/any-name/PIP_pipeline")

  expect_identical(
    as.character(gdm_inventory_path()),
    "/Volumes/any-name/PIP_pipeline/_inventory/inventory.fst"
  )
})

test_that("gdm_inventory_path() errors when the pipeline folder is not set", {
  withr::local_options(pipfun.main_dir = NULL)

  expect_error(gdm_inventory_path(), "pipeline folder is not set")
})

# aux_gdm_update() with made-up inputs --------------------------------------

# Runs the update with the given inventory and returns the table to be saved
run_gdm_update <- function(files, acronym = "SURV", module = "PC-GROUP") {
  version <- function(letter) {
    pattern <- paste0(".*_(V[^_]*)_", letter, "_.*")
    tolower(sub(pattern, "\\1", files, ignore.case = TRUE))
  }

  main_dir <- withr::local_tempdir()
  dir.create(file.path(main_dir, "_inventory"))
  fst::write_fst(
    data.table::data.table(
      filename       = files,
      country_code   = substr(files, 1, 3),
      surveyid_year  = substr(files, 5, 8),
      survey_acronym = acronym,
      vermast        = version("M"),
      veralt         = version("A"),
      module         = module
    ),
    file.path(main_dir, "_inventory", "inventory.fst")
  )
  withr::local_options(pipfun.main_dir = main_dir)

  saved <- NULL
  aux   <- list(
    pfw = data.table::data.table(
      country_code   = c("AAA", "BBB"),
      welfare_type   = c("consumption", "income"),
      surveyid_year  = c(2010L, 2011L),
      survey_year    = c(2010.5, 2011.5),
      survey_acronym = "SURV",
      inpovcal       = 1
    ),
    country_list = data.table::data.table(country_code = c("AAA", "BBB"))
  )

  testthat::local_mocked_bindings(
    pip_aux_save = function(...) {
      saved <<- list(...)
      TRUE
    },
    .package = "pipaux"
  )
  testthat::local_mocked_bindings(
    load_aux_data = function(measure, ...) data.table::copy(aux[[measure]]),
    .package      = "pipload"
  )
  testthat::local_mocked_bindings(
    load_from_gh = function(...) make_gdm_raw(),
    .package     = "pipfun"
  )

  aux_gdm_update(owner = "owner", branch = "20260401_TEST", detail = FALSE)
  saved$x
}

test_that("aux_gdm_update() names the newest version of a grouped survey", {
  files <- c(
    "AAA_2010_SURV_V01_M_V01_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_v01_M_v03_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_V01_M_V02_A_PIP_PC-GROUP.dta",
    "BBB_2011_SURV_V02_M_V01_A_PIP_PC-GROUP.dta",
    "BBB_2011_SURV_V01_M_V02_A_PIP_PC-GROUP.dta"
  )
  newest <- c(
    "AAA_2010_SURV_V01_M_V03_A_PIP_PC-GROUP",
    "BBB_2011_SURV_V02_M_V01_A_PIP_PC-GROUP"
  )

  # One row for each survey, in whatever order the inventory lists the files
  expect_identical(run_gdm_update(files)$survey_id, newest)
  expect_identical(run_gdm_update(rev(files))$survey_id, newest)
})

test_that("versions are compared as numbers", {
  files <- c(
    "AAA_2010_SURV_V01_M_V100_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_V01_M_V99_A_PIP_PC-GROUP.dta",
    "BBB_2011_SURV_V01_M_V01_A_PIP_PC-GROUP.dta"
  )

  expect_identical(
    run_gdm_update(files)$survey_id,
    c(
      "AAA_2010_SURV_V01_M_V100_A_PIP_PC-GROUP",
      "BBB_2011_SURV_V01_M_V01_A_PIP_PC-GROUP"
    )
  )
})

test_that("a version without a number stops the update", {
  files <- c(
    "AAA_2010_SURV_V01_M_V01_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_V02_M_VX_A_PIP_PC-GROUP.dta",
    "BBB_2011_SURV_V01_M_V01_A_PIP_PC-GROUP.dta"
  )

  expect_error(run_gdm_update(files), "must contain a number")
})

test_that("two files with the same version stop the update, a repeated one not", {
  files <- c(
    "AAA_2010_SURV_V01_M_V1_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_V01_M_V01_A_PIP_PC-GROUP.dta",
    "BBB_2011_SURV_V01_M_V01_A_PIP_PC-GROUP.dta"
  )

  expect_error(run_gdm_update(files))
  expect_identical(nrow(run_gdm_update(files[c(2, 2, 3)])), 2L)
})

test_that("country, acronym and module are the same in upper or lower case", {
  files <- c(
    "AAA_2010_SURV_V01_M_V01_A_PIP_PC-GROUP.dta",
    "aaa_2010_SURV_V01_M_V02_A_PIP_PC-GROUP.dta",
    "AAA_2010_surv_V01_M_V03_A_PIP_PC-GROUP.dta",
    "AAA_2010_SURV_V01_M_V04_A_PIP_pc-group.dta",
    "bbb_2011_surv_V01_M_V01_A_PIP_pc-group.dta"
  )
  acronym <- c("SURV", "SURV", "surv", "SURV", "surv")
  module  <- c("PC-GROUP", "PC-GROUP", "PC-GROUP", "pc-group", "pc-group")

  # Each of the versions 2 to 4 differs from the first in one code only
  for (last in 2:4) {
    rows <- c(1:last, 5)
    x    <- run_gdm_update(files[rows], acronym[rows], module[rows])

    expect_identical(x$survey_id, toupper(sub("[.]dta", "", files[c(last, 5)])))
  }
})
