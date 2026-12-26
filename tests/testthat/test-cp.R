# helper: minimal raw CP data table ---------------------------------------

make_cp_raw_table <- function(extra_cols = list(), ...) {
  dt <- data.table::data.table(
    country          = c("AAA", "BBB"),
    requestyear      = c(2010, 2011),
    welfaretype      = c("CONS", "INC"),
    coverage         = c("N", "U")
  )
  for (nm in names(extra_cols)) dt[[nm]] <- extra_cols[[nm]]
  modifyList(dt, list(...))
}

# clean_cp_names() --------------------------------------------------------

test_that("clean_cp_names() renames country to country_code", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_true("country_code" %in% names(result))
  expect_false("country" %in% names(result))
})

test_that("clean_cp_names() renames requestyear to reporting_year", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_true("reporting_year" %in% names(result))
  expect_false("requestyear" %in% names(result))
})

test_that("clean_cp_names() recodes welfaretype CONS to consumption", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_equal(result$welfare_type[1], "consumption")
})

test_that("clean_cp_names() recodes welfaretype INC to income", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_equal(result$welfare_type[2], "income")
})

test_that("clean_cp_names() recodes coverage N to national", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_equal(result$reporting_level[1], "national")
})

test_that("clean_cp_names() recodes coverage U to urban", {
  dt <- make_cp_raw_table(coverage = c("U", "R"))
  result <- clean_cp_names(dt)
  expect_equal(result$reporting_level[1], "urban")
  expect_equal(result$reporting_level[2], "rural")
})

test_that("clean_cp_names() lowercases all column names", {
  dt <- make_cp_raw_table(extra_cols = list(SI_POV_ALL = c(0.1, 0.2)))
  result <- clean_cp_names(dt)
  expect_true(all(names(result) == tolower(names(result))))
})

test_that("clean_cp_names() strips xyzd prefix pattern from names", {
  dt <- make_cp_raw_table(extra_cols = list(xyzdMxyzSI_POV_ALL = c(0.1, 0.2)))
  result <- clean_cp_names(dt)
  expect_false(any(grepl("xyzd", names(result))))
})

test_that("clean_cp_names() returns a data.table", {
  dt <- make_cp_raw_table()
  result <- clean_cp_names(dt)
  expect_s3_class(result, "data.table")
})

test_that("clean_cp_names() handles optional columns gracefully", {
  dt <- make_cp_raw_table(extra_cols = list(
    si_pov_gini = c(0.3, 0.4),
    pppyear     = c(2017, 2017)
  ))
  result <- clean_cp_names(dt)
  expect_true("gini" %in% names(result))
  expect_true("ppp_year" %in% names(result))
})

# aux_cp() / aux_cp_update() ----------------------------------------------

test_that("aux_cp() requires GitHub and filesystem access", {
  skip("requires GitHub and filesystem access")
})

# aux_cp_clean() with made-up files ------------------------------------------
#
# AAA has a row for each of two PPP years in its last year of chart5, as many
# countries have. BBB is not in chart5 at all.

cp_files <- function() {
  id_columns <- data.table::data.table(
    country = "AAA", requestyear = 2020, welfaretype = "CONS",
    survname = "SURV", coverage = "N", pppyear = c(2017, 2021)
  )
  add <- function(...) cbind(id_columns, data.table::data.table(...))

  files <- list(
    chart4 = add(gender = "", agegroup = "0-14", education = "",
                 distribution = "B40", si_pov_share_all = 0.5),
    KI1 = data.table::data.table(
      country = "AAA", requestyear = c(2019, 2020), si_pov_nahc = c(21, 20)
    ),
    chart1_chart2_KI2_data = data.table::data.table(id = 1, si_pov_all = 0.1),
    chart1_chart2_KI2_ID   = data.table::data.table(id = 1, country = "AAA"),
    chart5 = add(si_mpm_educ = 0.1, si_mpm_edue = 0.1, si_mpm_elec = 0.1,
                 si_mpm_imps = 0.1, si_mpm_impw = 0.1, si_mpm_mdhc = 0.2,
                 si_mpm_poor = 0.1),
    chart3 = add(comparability = 1, comparable_spell = "2020",
                 si_pov_gini = 0.3, si_pov_theil = 0.2),
    chart6_KI4 = data.table::data.table(
      country = "AAA", yearrange = "2015-2020", welfaretype = "CONS",
      coverage = "N", distribution = c("b40", "tot"), si_spr_pcap_zg = c(1, 2),
      pppyear = 2021
    ),
    # The rows are not in the order of the years
    KI5_KI6_KI7 = data.table::data.table(
      country           = c("BBB", "AAA", "AAA", "AAA", "AAA", "BBB"),
      requestyear       = c(2020, 2020, 2018, 2019, 2021, 2019),
      sp_pop_totl       = c(6, 3, 1, 2, NA, 5),
      ny_gnp_pcap_cd    = c(600, 300, 100, 200, NA, 500),
      ny_gdp_mktp_kd_zg = c(0.6, NA, 0.1, 0.2, 0.4, 0.5)
    ),
    chart5_venn_mrv = data.table::data.table(
      country = c("AAA", "BBB"), requestyear = 2020, welfaretype = "INC",
      survname = "SURV", coverage = c("N", "O"), pppyear = 2021, venn_d_1 = 0.1
    )
  )
  names(files) <- paste0("indicator_values_country_", names(files))
  files
}

test_that("income per person and growth have two different years by country", {
  files <- cp_files()
  x     <- aux_cp_clean(files, names(files))$key_indicators

  expect_identical(x$gni$country_code, c("AAA", "AAA", "BBB", "BBB"))
  expect_identical(x$gni$reporting_year, c(2019, 2020, 2019, 2020))
  expect_identical(x$gni$gni, c(200, 300, 500, 600))
  expect_identical(x$gni$latest, c(FALSE, TRUE, FALSE, TRUE))

  # 2020 has no value of growth for AAA
  expect_identical(x$gdp_growth$reporting_year, c(2019, 2021, 2019, 2020))
  expect_identical(x$gdp_growth$gdp_growth, c(0.2, 0.4, 0.5, 0.6))

  expect_identical(x$reporting_pop$reporting_year, c(2020, 2020))
  expect_identical(x$reporting_pop$reporting_pop, c(3, 6))
})

test_that("the indicators that depend on the PPP year keep one row for each", {
  files <- cp_files()
  x     <- aux_cp_clean(files, names(files))$key_indicators

  expect_identical(x$mpm_headcount$ppp_year, c(2017, 2021))
  expect_identical(x$headcount_national$headcount_national, c(20, 20))
})

test_that("the table of the Venn chart is kept, with the coverage other", {
  files <- cp_files()
  venn  <- aux_cp_clean(files, names(files))$charts$venn

  expect_identical(venn$country_code, c("AAA", "BBB"))
  expect_identical(venn$survey_coverage, c("national", "other"))
  expect_identical(venn$reporting_level, c("national", "other"))
  expect_true("venn_d_1" %in% names(venn))
})
