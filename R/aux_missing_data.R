#' Create table with missing countries
#'
#' Lists the country-years that have no estimate from surveys: every year of a
#' country without surveys in PFW and, for the other countries, the years in
#' which neither GDP nor PCE has a value at any reporting level. A row of GDP
#' or PCE without a value does not count as data.
#'
#' `welfare_type` is `"income"` when the country is high income in that year
#' and `"consumption"` otherwise. A year without income group takes the next
#' known group of the country or, after the last known one, that last group. A
#' country without any known group is `"consumption"`.
#'
#' @inheritParams aux_cpi
#' @inheritParams pipfun::load_from_gh
#' @param verbose logical: If TRUE, print verbose output. Default is FALSE.
#'
#' @return if `action = "update"` returns logical. If `action = "load"` returns
#'   a data.table
#' @export
aux_missing_data <- function(action  = c("update", "load"),
                             owner   = getOption("pipfun.ghowner"),
                             verbose = FALSE,
                             tag     = NULL
                             ) {

  measure <- "missing_data"
  action <- match.arg(action)

  wrk_release <- get_from_auxenv(key = "wrk_release")

  release        <- wrk_release$release
  identity       <- wrk_release$identity
  branch         <- paste0(release, "_", identity)


  if (is.null(tag)) {
    tag <- paste0(release, "_", identity)
  }

#   ________________________________________________________________
#   Computations                                              ####


  if (action == "update") {

    # Load data ------

    gdp <- pipload::load_aux_data(measure = "gdp", verbose = verbose)

    pce <- pipload::load_aux_data(measure = "pce", verbose = verbose)

    pfw <- pipload::load_aux_data(measure = "pfw", verbose = verbose)

    pop <- pipload::load_aux_data(measure = "pop", verbose = verbose)

    cl <- pipload::load_aux_data(measure = "country_list", verbose = verbose)

    ig <- pipload::load_aux_data(measure = "income_groups", verbose = verbose)

    ref_years <- gls$PIP_REF_YEARS

    # Prepare NAC data ------

    # Standardize ^_data_level ^_domain column names
    setnames(pce, names(pce) ,sub("^pce[_]", "nac_", names(pce)))
    setnames(gdp, names(gdp) ,sub("^gdp[_]", "nac_", names(gdp)))

    nac <- joyn::joyn(gdp, pce,
                       by         = c(
                         "country_code", "year", "reporting_level"),
                       match_type = "1:1",
                       reportvar  = FALSE,
                       verbose    = FALSE,
                       keep       = "full")

    nac <-
      nac[year %in% ref_years
      ][,
        intersect("nac_domain", names(nac)) := NULL]



    # Prepare Grid of all countries and ref years ---------

    cl <- cl[, c("country_code", "region_code")]

    gr <- CJ(cl$country_code, ref_years)
    setnames(gr, c("country_code", "year"))

    setorder(gr, country_code, year)

    # Prepare PFW data -------

    # domvar <- grep("domain$", names(pfw), value = TRUE) # all domains
    domvar <- grep("(gdp|pce)_domain$", names(pfw), value = TRUE) # data_level vars
    idvars <- c("country_code", "year", "welfare_type")
    keepv  <- c(idvars, domvar)
    dom <- pfw[inpovcal == 1
    ][, ..keepv]

    # pfw[, mdom := max(.SD[, mget(domvar)]), by = .I]  # when 1.14.3 becomes available
    dom[,
        #  Create row position (must be done in 1.14.2)
        n := .I
    ][,
      # max reporting year per country/year
      mdom := max(.SD[, mget(domvar)]), by = n
    ]

    dom <- dom[,
               .(country_code, year, welfare_type, mdom)]

    ## National data ------------
    domn <- dom[mdom == 1]

    domn <- domn[,
                 nac_data_level := "national"]

    ## Urban/Rural data -----------
    domu <-  dom[mdom == 2]
    domr <-  dom[mdom == 2]

    domu <- domu[,
                 nac_data_level := "urban"]

    domr <- domr[,
                 nac_data_level := "rural"]

    ## append national and urban/rural sections ----

    dom2 <-
      list(domn, domu, domr)  |>
      rbindlist()

    dom2 <- unique(dom2[, c("country_code", "year", "nac_data_level")])


    ## Survey availability -----------
    svav <- unique(pfw[, .(country_code, year)])

    ctr_with_survey <- svav[, unique(country_code)] # countries with survey

    # Find countries/years with no survey ------
    ct_nosv <- gr[!country_code %in% ctr_with_survey]

    # Find countries with no GDP or PCE ------------------
    ct_sv <- gr[country_code %in% ctr_with_survey] # countries with survey

    # Join grid of countries with at least one survey in to the NAC data. Those
    # in the grid that are not in the NAC should be considered as missind data
    # as well Those that are in NAC but are not ingrid are those without survey,
    # which we took care above. A row without a value is not data: the GDP table
    # keeps such rows, for example where a forecast is missing.

    ct_nonac <- joyn::joyn(ct_sv,
                            nac[!is.na(gdp) | !is.na(pce)],
                            by = c("country_code", "year"),
                            match_type = "1:m",
                            verbose = FALSE)


    ct_nonac <-
      ct_nonac[.joyn == "x"
               ][,
                 c("country_code", "year")
                 ]


    # Get Countries with missing data ---------

    ct_miss_data <-
      list(ct_nosv, ct_nonac) |>
      rbindlist(use.names = TRUE)


    setorder(ct_miss_data, country_code, year)


# Add region_code -------
  ct_miss_data <- joyn::joyn(ct_miss_data, cl,
                              by = "country_code",
                              keep = "left",
                              match_type = "m:1",
                              reportvar = FALSE,
                              verbose = FALSE)


# Join  with pop data -----
    pop <-
      pop[reporting_level == "national"
      ][,
        reporting_level := NULL
      ]

    setnames(pop, "pop", "reporting_pop")
    # Filter pop with missing data countries
    pop_md <-
      pop[ct_miss_data,
          on = c("country_code", "year")]

# Add welfare type -----
    # Gaps are filled over every year with a known group, also years outside the
    # reference years, and not only over the missing ones. So the type of a year
    # does not depend on which other years are missing.
    all_years <- unique(rbind(gr, ig[, .(country_code, year)]))

    ig_all <- ig[all_years,
                 on = c("country_code", "year"),
                 .(country_code, year, income_group_code)]

    # aux_income_groups() writes a group it does not know as empty text
    ig_all[income_group_code == "", income_group_code := NA_character_]

    setorder(ig_all, country_code, year)

    ig_all[,
           income_group_code := na_locf(na_focb(income_group_code)),
           by = country_code]

    # %in% is FALSE for a country without any known group
    ig_all[,
           welfare_type := fifelse(income_group_code %in% "HIC",
                                   "income",
                                   "consumption")]

    pop_md[ig_all,
           on = c("country_code", "year"),
           welfare_type := i.welfare_type]

##  Save data                                                    ####
    key_cols <- c("country_code", "year")
    setattr(pop_md, "aux_key", key_cols)

    saved <- pip_aux_save(
      x        = pop_md,
      id       = measure,
      pk       = key_cols,
      code     = aux_missing_data,
      code_label = "aux_missing_data"
    )

    return(invisible(saved))

  } else {

    df <- pipload::load_aux_data(measure = measure, verbose = verbose)

    return(df)  
  }

}
