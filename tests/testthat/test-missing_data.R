# aux_missing_data(action = "update") with made-up inputs ------------------
#
# Every input is a small table for the years 2000 to 2003:
#
# AAA  survey; GDP has a row but no value in 2002-2003, no PCE  -> 2002-2003
# BBB  survey; GDP has no value in 2003, PCE has one            -> never
# CCC  survey; 2003 has an urban value only                     -> never
# DDD  survey; no row at all in 2000                            -> 2000
# EEE  no survey; high income, known only in 2001-2002          -> all years
# FFF  no survey; high income until 2001, then upper middle     -> all years
# GGG  no survey and no income group                            -> all years

missing_data_inputs <- function() {
  # Doubles, as in the saved tables
  years <- as.numeric(2000:2003)

  nac_rows <- function(country, year, value, level = "national") {
    data.table::data.table(
      country_code    = country,
      year            = year,
      reporting_level = level,
      value           = value
    )
  }

  gdp <- rbind(
    nac_rows("AAA", years, c(10, 11, NA, NA)),
    nac_rows("BBB", years, c(10, 11, 12, NA)),
    nac_rows("CCC", years, c(10, 11, 12, NA)),
    nac_rows("CCC", years, c(10, 11, 12, 13), level = "urban"),
    nac_rows("DDD", 2001:2003, c(11, 12, 13)),
    nac_rows("EEE", years, c(10, 11, 12, 13))
  )
  data.table::setnames(gdp, "value", "gdp")

  pce <- nac_rows("BBB", years, c(5, 6, 7, 8))
  data.table::setnames(pce, "value", "pce")

  countries <- c("AAA", "BBB", "CCC", "DDD", "EEE", "FFF", "GGG")

  country_list <- data.table::data.table(
    country_code = countries,
    region_code  = "REG"
  )

  pfw <- data.table::data.table(
    country_code = c("AAA", "BBB", "CCC", "DDD"),
    year         = 2001,
    welfare_type = "consumption",
    inpovcal     = 1,
    gdp_domain   = 1,
    pce_domain   = 1
  )

  pop <- data.table::CJ(
    country_code    = countries,
    year            = years,
    reporting_level = c("national", "urban")
  )
  pop[, pop := fifelse(reporting_level == "national", 100, 40)]

  income_groups <- data.table::data.table(
    country_code = c(
      rep("AAA", 4), rep("DDD", 4), rep("EEE", 2), rep("FFF", 4)
    ),
    year = c(years, years, 2001:2002, years),
    income_group_code = c(
      "LIC", "LIC", "LIC", "LIC",
      "HIC", "HIC", "HIC", "HIC",
      "HIC", "HIC",
      "HIC", "HIC", "UMIC", "UMIC"
    )
  )

  list(
    gdp           = gdp,
    pce           = pce,
    pfw           = pfw,
    pop           = pop,
    country_list  = country_list,
    income_groups = income_groups
  )
}

# Runs the update on the made-up inputs and returns what would be saved
run_missing_data <- function(inputs = missing_data_inputs()) {
  saved <- NULL

  testthat::local_mocked_bindings(
    get_from_auxenv = function(key) {
      list(release = "20260401", identity = "TEST")
    },
    pip_aux_save = function(...) {
      saved <<- list(...)
      TRUE
    },
    gls = list(PIP_REF_YEARS = 2000:2003),
    .package = "pipaux"
  )
  testthat::local_mocked_bindings(
    load_aux_data = function(measure, verbose) {
      data.table::copy(inputs[[measure]])
    },
    .package = "pipload"
  )

  aux_missing_data(action = "update")
  saved
}

years_listed <- function(x, country) {
  as.integer(x[country_code == country, year])
}

test_that("a year whose GDP and PCE have no value counts as missing", {
  x <- run_missing_data()$x

  expect_identical(years_listed(x, "AAA"), 2002:2003)
  expect_identical(years_listed(x, "DDD"), 2000L)
})

test_that("one value of GDP or PCE, at any level, is enough", {
  x <- run_missing_data()$x

  expect_identical(years_listed(x, "BBB"), integer(0))
  expect_identical(years_listed(x, "CCC"), integer(0))
})

test_that("the order in which GDP and PCE are sorted does not matter", {
  expected <- run_missing_data()$x

  inputs <- missing_data_inputs()
  data.table::setkeyv(inputs$gdp, c("year", "country_code"))
  data.table::setkeyv(inputs$pce, c("reporting_level", "year"))

  expect_equal(run_missing_data(inputs)$x, expected)

  # One value of GDP for one country and one of PCE for another
  inputs     <- missing_data_inputs()
  inputs$gdp <- inputs$gdp[country_code == "AAA" & year == 2001]
  inputs$pce <- inputs$pce[country_code == "BBB" & year == 2000]
  data.table::setkeyv(inputs$gdp, c("year", "country_code"))

  x <- run_missing_data(inputs)$x

  expect_identical(years_listed(x, "AAA"), c(2000L, 2002L, 2003L))
  expect_identical(years_listed(x, "BBB"), 2001:2003)
})

test_that("a country without surveys is listed in every year", {
  x <- run_missing_data()$x

  expect_identical(years_listed(x, "EEE"), 2000:2003)
  expect_identical(years_listed(x, "FFF"), 2000:2003)
  expect_identical(years_listed(x, "GGG"), 2000:2003)
})

test_that("the welfare type follows the income group of the year", {
  x <- run_missing_data()$x

  expect_identical(
    x[country_code == "FFF", welfare_type],
    c("income", "income", "consumption", "consumption")
  )
  expect_identical(x[country_code == "DDD", welfare_type], "income")
  expect_identical(
    x[country_code == "AAA", welfare_type],
    rep("consumption", 2)
  )
})

test_that("years without income group take the nearest known one", {
  x <- run_missing_data()$x

  expect_identical(x[country_code == "EEE", welfare_type], rep("income", 4))
})

test_that("an income group written as empty text is not known", {
  inputs <- missing_data_inputs()
  inputs$income_groups[
    country_code == "FFF",
    income_group_code := c("LIC", "", "HIC", "HIC")
  ]

  x <- run_missing_data(inputs)$x

  expect_identical(
    x[country_code == "FFF", welfare_type],
    c("consumption", "income", "income", "income")
  )
})

test_that("a group known only outside the reference years is used", {
  inputs <- missing_data_inputs()
  inputs$income_groups <- rbind(
    inputs$income_groups,
    data.table::data.table(
      country_code      = "GGG",
      year              = 2004L,
      income_group_code = "HIC"
    )
  )

  x <- run_missing_data(inputs)$x

  expect_identical(x[country_code == "GGG", welfare_type], rep("income", 4))
  expect_identical(years_listed(x, "GGG"), 2000:2003)
})

test_that("a gap at the end takes the last known group, not the first", {
  inputs <- missing_data_inputs()
  inputs$income_groups <- data.table::data.table(
    country_code      = c("FFF", "FFF"),
    year              = c(1999, 2001),
    income_group_code = c("LIC", "HIC")
  )

  x <- run_missing_data(inputs)$x

  expect_identical(x[country_code == "FFF", welfare_type], rep("income", 4))
})

test_that("random groups with gaps follow the rule year by year", {
  years  <- 1996:2007
  groups <- c("HIC", "LIC", "LMIC", "UMIC", "", NA_character_)

  # The rule, written out: own group, else the next known, else the last known
  group_by_hand <- function(codes, year) {
    known <- years[!is.na(codes) & codes != ""]
    if (length(known) == 0) {
      return(NA_character_)
    }
    later <- known[known >= year]
    from  <- if (length(later) > 0) min(later) else max(known)
    codes[years == from]
  }

  set.seed(20261226)
  for (i in seq_len(50)) {
    codes  <- sample(groups, length(years), replace = TRUE)
    inputs <- missing_data_inputs()
    inputs$income_groups <- data.table::data.table(
      country_code      = "FFF",
      year              = years,
      income_group_code = codes
    )

    x      <- run_missing_data(inputs)$x
    byhand <- vapply(2000:2003, group_by_hand, character(1), codes = codes)

    expect_identical(
      x[country_code == "FFF", welfare_type],
      ifelse(byhand %in% "HIC", "income", "consumption")
    )
  }
})

test_that("a country without any income group is consumption", {
  x <- run_missing_data()$x

  expect_identical(
    x[country_code == "GGG", welfare_type],
    rep("consumption", 4)
  )
})

test_that("the saved table has one row per country and year", {
  saved <- run_missing_data()

  expect_identical(saved$id, "missing_data")
  expect_identical(saved$pk, c("country_code", "year"))
  expect_identical(anyDuplicated(saved$x, by = saved$pk), 0L)
  expect_named(
    saved$x,
    c("country_code", "year", "reporting_pop", "region_code", "welfare_type")
  )
  expect_true(all(saved$x$reporting_pop == 100))
  expect_type(saved$x$year, "double")
})
