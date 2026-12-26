make_valid_cpi_raw_fixture <- function(sha = "sha_cpi_v1", cpi2017_first = 1.2) {
  dt <- data.table::data.table(
    region           = c("SSA", "EAP"),
    code             = c("AAA", "BBB"),
    countryname      = c("Country A", "Country B"),
    year             = c(2010, 2011),
    survname         = c("Survey A", "Survey B"),
    ref_year         = c(2010.0, 2011.0),
    cpi_domain       = c("National", "Urban/Rural"),
    cpi_domain_value = c(0, 1),
    cpi_replication  = c(1, 1),
    cpi_data_level   = c(2, 1),
    cpi2005          = c(TRUE, FALSE),
    cpi2011          = c(1.0, 1.1),
    cpi2017          = c(cpi2017_first, 1.3),
    cpi2021          = c(1.4, 1.5),
    cpi2011_unadj    = c(1.0, 1.1),
    cpi2017_unadj    = c(cpi2017_first, 1.3),
    cpi2021_unadj    = c(1.4, 1.5),
    version          = c("v1", "v1"),
    comparability    = c(1, 1),
    cur_adj          = c(1.0, 1.0),
    survey_coverage  = c("national", "urban"),
    comparable       = c(1, 1),
    change_cpi2017   = c(0, 0),
    change_icp2017   = c(0, 0),
    change_cpi2011   = c(0, 1),
    change_icp2011   = c(0, 0),
    cpi_id           = c("CPI_v1", "CPI_v1"),
    cpi_domain_var   = c("var1", "var2"),
    cpi2011_SM21     = c(1.0, 1.1),
    cpi2017_SM21     = c(1.2, 1.3)
  )
  data.table::setattr(dt, "gh", list(gh_raw_sha = sha, branch = "20260324_TEST"))
  dt
}

make_valid_ppp_raw_fixture <- function(sha = "sha_ppp_v1", add_v2_2017 = FALSE) {
  dt <- data.table::data.table(
    CountryName      = c("Country A", "Country B"),
    code             = c("AAA", "BBB"),
    CoverageType     = c("National", "Urban"),
    ppp_2005_v1_v1   = c(1.0, 2.0),
    ppp_2011_v1_v1   = c(1.1, 2.1),
    ppp_2011_v1_v2   = c(1.2, 2.2),
    ppp_2011_v2_v1   = c(1.3, 2.3),
    ppp_2011_v2_v2   = c(1.35, 2.35),
    ppp_2017_v1_v1   = c(1.4, 2.4),
    ppp_2017_v1_v2   = c(1.5, 2.5),
    ppp_2021_v1_v1   = c(1.6, 2.6),
    ppp_2021_v1_v2   = c(1.7, 2.7),
    source_ppp_2011  = c(1, 1),
    source_ppp_2005  = c(1, 1),
    Time             = c("2011", "2017"),
    datalevel        = c(2, 1),
    ppp_domain       = c(1, 2),
    ppp_domain_value = c(1, 2),
    ppp_domain_var   = c("var1", "var2"),
    oldicp2005       = c(1.0, 2.0),
    oldicp2011       = c(1.1, 2.1),
    Seriesname       = c("Series A", "Series B"),
    note_may192020   = c("", "")
  )
  if (isTRUE(add_v2_2017)) {
    dt[, ppp_2017_v2_v1 := c(1.85, 2.85)]
  }
  data.table::setattr(dt, "gh", list(gh_raw_sha = sha, branch = "20260324_TEST"))
  dt
}

make_valid_pfw_raw_fixture <- function(sha = "sha_pfw_v1") {
  dt <- data.table::data.table(
    region             = c("SSA", "EAP"),
    code               = c("AAA", "BBB"),
    reg_pcn            = c("SSA", "EAP"),
    ctryname           = c("Country A", "Country B"),
    year               = c(2010, 2011),
    surveyid_year      = c(2010L, 2011L),
    timewp             = c(1.0, 2.0),
    fieldwork          = c(2010.0, 2011.0),
    survname           = c("Survey A", "Survey B"),
    link               = c("", ""),
    altname            = c("", ""),
    survey_time        = c("2010", "2011"),
    wbint_link         = c(1, 1),
    wbext_link         = c(1, 1),
    alt_link           = c(0, 0),
    pip_meta           = c(1, 1),
    surv_title         = c("Title A", "Title B"),
    surv_producer      = c("Producer A", "Producer B"),
    survey_coverage    = c("N", "U"),
    datatype           = c("C", "I"),
    use_imputed        = c(0, 1),
    use_microdata      = c(1, 0),
    use_bin            = c(0, 0),
    use_groupdata      = c(0, 1),
    rep_year           = c(2010, 2011),
    comparability      = c(1, 2),
    comp_note          = c("", ""),
    preferable         = c("", ""),
    display_cp         = c(1, 0),
    fieldwork_range    = c("", ""),
    ref_year           = c(2010.5, 2011.5),
    newref             = c("", ""),
    ref_year_des       = c(1.0, 2.0),
    wf_baseprice       = c("", ""),
    wf_baseprice_note  = c("", ""),
    wf_baseprice_des   = c(-9, -8),
    wf_spatial_des     = c(0, 1),
    wf_spatial_var     = c("", ""),
    cpi_replication    = c(-9, 1),
    cpi_domain         = c(1, 2),
    cpi_domain_var     = c("", ""),
    wf_currency_des    = c(0, 2),
    ppp_replication    = c(-9, 1),
    ppp_domain         = c(1, 2),
    ppp_domain_var     = c("", ""),
    wf_add_temp_des    = c(-9, 0),
    wf_add_temp_var    = c(0, 1),
    wf_add_spatial_des = c(-9, 0),
    wf_add_spatial_var = c(0, 1),
    tosplit            = c(NA_real_, 1),
    tosplit_var        = c("", ""),
    inpovcal           = c(1, 1),
    oth_welfare1_type  = c("I", ""),
    oth_welfare1_var   = c("", ""),
    gdp_domain         = c(1, 2),
    pce_domain         = c(1, 2),
    pop_domain         = c(1, 2),
    pfw_id             = c("id1", "id2")
  )
  data.table::setattr(dt, "gh", list(gh_raw_sha = sha, branch = "20260324_TEST"))
  dt
}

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
