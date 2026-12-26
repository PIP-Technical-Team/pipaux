#' PIP PPP
#'
#' Load or update PPP data. A direct update saves the list of vintages
#' in the same folder as the PPP table, including when an alias is given.
#'
#' @param detail has an option TRUE/FALSE, default value is FALSE
#' @param ppp_defaults logical: whether to set default PPP
#' @inheritParams aux_pfw
#' @inheritParams pipfun::load_from_gh
#' @param verbose logical: If TRUE, print verbose output. Default is FALSE.
#' @param ... Additional arguments passed to `pip_aux_save()` when `action = "update"`.
#' @return For `action = "load"`, the loaded `data.table`. For `action = "update"`,
#'   invisibly returns the save-result list from `pip_aux_save()` containing
#'   `path`, `version_id`, and `skipped`.
#' @export
#' @import data.table
aux_ppp <- function(action = c("update", "load"),
                    owner   = getOption("pipfun.ghowner"),
                    tag     = NULL,
                    detail  = getOption("pipaux.detail.raw"),
                    verbose = FALSE,
                    ppp_defaults = TRUE,
                    ...) {

  wrk_release <- get_from_auxenv(key = "wrk_release")

  release        <- wrk_release$release
  identity       <- wrk_release$identity
  branch         <- paste0(release, "_", identity)

  if (is.null(tag)) {
    tag <- paste0(release, "_", identity)
  }

  #   ____________________________________________________________________________
  #   on.exit                                                                 ####
  on.exit({

  })

  #   ____________________________________________________________________________
  #   Defenses                                                                ####
  measure <- "ppp"
  action <- match.arg(action)


  stopifnot( exprs = {

  }
  )

  #   ____________________________________________________________________________
  #   Early returns                                                           ####
  if (FALSE) {
    return()
  }

  #   ____________________________________________________________________________
  #   Computations                                                            ####
  if (action == "update") {

    aux_ppp_update(owner   = owner,
                   branch  = branch,
                   tag     = tag,
                   detail  = detail,
                   verbose = verbose,
                   ...)
  }
  else {
    load_table(measure = measure, verbose = verbose)
  }


}

#' Clean PPP data from datalibweb to meet PIP protocols
#'
#' @param y dataset with PPP data from `aux_ppp_update()`.
#' @param default_year numeric: ICP round year. Default is 2011
#'
#' @keywords internal
aux_ppp_clean <- function(y, default_year = getOption("pipaux.pppyear")) {
  if (is.null(default_year)) {
    default_year <- 2017
  }
  x <- data.table::as.data.table(y)

  y <- melt(x,
            id.vars       = c("code", "ppp_domain", "datalevel"),
            measure.vars  = patterns("^ppp_[0-9]{4}_[Vv][0-9]_[Vv][0-9]$"),
            variable.name = "ver",
            value.name    = "ppp"
  )

  y[
    ,
    c("p", "ppp_year", "release_version", "adaptation_version") := tstrsplit(ver, "_")
  ][
    ,
    `:=`(
      ppp_year   = as.numeric(ppp_year),
      ppp_domain = as.character(ppp_domain),
      datalevel  = as.character(datalevel)
    )
  ][
    ,
    # This part should not exist if the raw data
    # has been properly created
    ppp_data_level := fcase(
      ppp_domain %chin% c("urban/rural", "2") & datalevel == "0", "rural",
      ppp_domain %chin% c("urban/rural", "2") & datalevel == "1", "urban",
      ppp_domain %chin% c("national", "1") & datalevel %chin% c("2", "", NA_character_), "national",
      default = ""
    )
  ][
    ,
    c("p", "ver", "datalevel") := NULL
  ]

  setorder(y, code, ppp_year, release_version, adaptation_version)

  #--------- Get default version ---------

  y[ # Find Max release version
    ,
    d1 := release_version == max(release_version),
    by = .(code, ppp_year)
  ][
    # Find max adaptation version of the max release
    ,
    d2 := d1 & (adaptation_version == max(adaptation_version[d1])),
    by = .(code, ppp_year)
  ][
    ,
    # get intersection
    `:=`(
      ppp_default         = (d1 & d2 & ppp_year == default_year),
      ppp_default_by_year = (d1 & d2),
      country_code        = code
    )
  ][
    ,
    # Remove unnecessary variables
    c("d1", "d2", "code") := NULL
  ]

  setcolorder(
    y,
    c(
      "country_code",
      "ppp_year",
      "release_version",
      "adaptation_version",
      "ppp",
      "ppp_default",
      "ppp_default_by_year",
      "ppp_domain",
      "ppp_data_level"
    )
  )

  y <- unique(y) # remove duplicates

  # Remove non WDI countries
  non_wdi <- c("BES", "EGZ", "RUT", "SDO")
  if (any(y$country_code %in% non_wdi)) {
    y <- y[!(country_code %in% non_wdi)]
  }

  return(y)
}

#' Update PPP
#'
#' @inheritParams pipfun::load_from_gh
#' @keywords internal
aux_ppp_update <- function(owner   = getOption("pipfun.ghowner"),
                           branch  = NULL,
                           tag     = NULL,
                           verbose = FALSE,
                           detail  = getOption("pipaux.detail.raw"),
                           ...) {

  tag <- branch

  #   ____________________________________________________________________________
  #   set up                                                                  ####

  measure <- "ppp"


  #   ____________________________________________________________________________
  #   Load raw data                                                           ####

  ppp <- load_source(
    measure = measure,
    owner  = owner,
    branch = branch,
    tag    = tag,
    ext    = "csv"
  )

  gh <- attr(ppp, "gh")

  # validate ppp raw data
  ppp_validate_raw(ppp = ppp, detail = detail)

  #   ____________________________________________________________________________
  #   cleaning                                                                ####

  # Clean data
  ppp <- aux_ppp_clean(ppp, default_year = aux_value(getOption("pipaux.pppyear")))



  # Remove any non-WDI countries
  cl <- load_table(measure = "country_list", verbose = FALSE)

  ppp <- ppp[country_code %in% cl$country_code]


  ##  ............................................................................
  ##  Special cases                                                           ####

  # Hardcode domain / data_level fix for NRU
  ppp$ppp_domain <-
    ifelse(ppp$country_code == "NRU" & is.na(ppp$ppp_domain),
           1, ppp$ppp_domain
    )
  ppp$ppp_data_level <-
    ifelse(ppp$country_code == "NRU" & ppp$ppp_data_level == "",
           "national", ppp$ppp_data_level
    )


  #   ____________________________________________________________________________
  #   Saving                                                                  ####

  # drop ppp_domain
  ppp <- ppp[, -c("ppp_domain")]

  ppp <- ppp |> setnames("ppp_data_level", "reporting_level",
                         skip_absent = TRUE)

  setattr(ppp,
          "gh", gh)

  # validate ppp output data
  ppp_validate_output(ppp = ppp,
                      detail = detail)

  if (identical(branch, "main")) {
    branch <- ""
  }

  # Set other attributes ________________ #

  # Aux measure name
  setattr(ppp, "aux_name", "ppp")


  # Keys identifying the data
  key_cols <- c("country_code", "reporting_level", "ppp_year", "release_version", "adaptation_version")
  setattr(ppp, "aux_key", key_cols)

  setkeyv(ppp, key_cols)


  # _____________________ #####
  # Saving ####


  saved <- pip_aux_save(
    x          = ppp,
    id         = measure,
    pk         = key_cols,
    metadata   = list(gh = gh),
    code       = aux_ppp_update,
    code_label = "aux_ppp_update",
    verbose    = verbose,
    ...
  )


  # When called by hand, both tables belong in the same store.
  if (is.null(.pipaux$collect)) {
    save_ppp_vintages(ppp, verbose, list(...)$alias)
  }
  return(invisible(saved))
}

#' PPP vintages: the versions of the PPPs in the PPP table
#'
#' @inheritParams aux_countries
#' @keywords internal
aux_ppp_vintage <- function(action = c("update", "load"), verbose = FALSE) {
  measure <- "ppp_vintage"
  action  <- match.arg(action)
  if (action == "load") return(load_table(measure = measure, verbose = verbose))

  ppp <- load_table(measure = "ppp", ppp_defaults = FALSE)

  save_ppp_vintages(ppp, verbose)
}

save_ppp_vintages <- function(ppp, verbose, alias = NULL) {
  vars        <- c("ppp_year", "release_version", "adaptation_version")
  ppp_vintage <- unique(ppp[, ..vars], by = vars)
  setnames(ppp_vintage, vars[2:3], c("ppp_rv", "ppp_av"))

  key_cols <- c("ppp_year", "ppp_rv", "ppp_av")
  setattr(ppp_vintage, "aux_key", key_cols)
  setkeyv(ppp_vintage, key_cols)

  pip_aux_save(x = ppp_vintage, id = "ppp_vintage", pk = key_cols,
               alias = alias,
               code = save_ppp_vintages, code_label = "save_ppp_vintages",
               verbose = verbose)
}

#' Validate output ppp data
#'
#' @param ppp output ppp data
#' @param detail has an option TRUE/FALSE, default value is FALSE
#' @import data.validator
#' @importFrom assertr in_set not_na is_uniq
#' @keywords internal
#'
#' @export
ppp_validate_output <- function(ppp, detail = getOption("pipaux.detail.output")){

  stopifnot("PPP output data is not loaded" = !is.null(ppp))

  report <- data_validation_report()

  validate(ppp, name = "PPP output data validation") |>
    validate_if(is.character(country_code),
                description = "`country_code` should be character") |>
    validate_if(is.numeric(ppp_year),
                description = "`ppp_year` should be character") |>
    validate_if(is.character(release_version),
                description = "`release_version` should be character") |>
    validate_if(is.character(adaptation_version),
                description = "`adaptation_version` should be character") |>
    validate_if(is.numeric(ppp),
                description = "`ppp` should be numeric") |>
    validate_if(is.logical(ppp_default),
                description = "`ppp_default` should be numeric") |>
    validate_if(is.logical(ppp_default_by_year),
                description = "`ppp_default_by_year` should be numeric") |>
    # validate_if(is.character(ppp_domain),
    #             description = "`ppp_domain` should be character") |>
    # validate_cols(in_set(c("1", "2")),
    #               ppp_domain, description = "`ppp_domain` values within range") |>
    validate_if(is.character(reporting_level),
                description = "`reporting_level` should be character") |>
    validate_cols(in_set(c("national", "rural", "urban")),
                  reporting_level, description = "`reporting_level` values within range") |>
    validate_cols(not_na, country_code, ppp_year, reporting_level,
                  adaptation_version, release_version,
                  description = "no missing values in key variables") |>
    validate_if(assertr::is_uniq(country_code, ppp_year,
                        reporting_level, adaptation_version, release_version),
                description = "no duplicate records in key variables") |>
    add_results(report)

  validation_record <- get_results(report, unnest = FALSE) |>
    setDT()

  if (any(validation_record[["type"]] == "error")){
    get_error_validation(validation_record, detail)
  }

}

#' Validate raw ppp data
#'
#' @param ppp raw ppp data, as loaded via `pipfun::load_from_gh`
#' @param detail has an option TRUE/FALSE, default value is FALSE
#' @import data.validator
#' @importFrom assertr in_set not_na is_uniq
#' @keywords internal
#'
#' @export
ppp_validate_raw <- function(ppp, detail = getOption("pipaux.detail.raw")){

  stopifnot("PPP raw data is not loaded" = !is.null(ppp))

  report <- data_validation_report()

  validate(ppp, name = "PPP raw data validation") |>
    validate_if(is.character(CountryName),
                description = "`CountryName` should be character") |>
    validate_if(is.character(code),
                description = "`code` should be character") |>
    validate_if(is.character(CoverageType),
                description = "`CoverageType` should be character") |>
    validate_cols(in_set(c("National", "Rural", "Urban")),
                  CoverageType, description = "`CoverageType` values within range") |>
    validate_if(is.numeric(ppp_2005_v1_v1),
                description = "`ppp_2005_v1_v1` should be numeric") |>
    validate_if(is.numeric(ppp_2011_v1_v1),
                description = "`ppp_2011_v1_v1` should be numeric") |>
    validate_if(is.numeric(ppp_2011_v2_v1),
                description = "`ppp_2011_v2_v1` should be numeric") |>
    validate_if(is.numeric(ppp_2011_v1_v2),
                description = "`ppp_2011_v1_v2` should be numeric") |>
    validate_if(is.numeric(ppp_2011_v2_v2),
                description = "`ppp_2011_v2_v2` should be numeric") |>
    validate_if(is.numeric(ppp_2017_v1_v1),
                description = "`ppp_2017_v1_v1` should be numeric") |>
    validate_if(is.numeric(ppp_2017_v1_v2),
                description = "`ppp_2017_v1_v2` should be numeric") |>
    validate_if(is.numeric(source_ppp_2011),
                description = "`source_ppp_2011` should be numeric") |>
    validate_if(is.numeric(source_ppp_2005),
                description = "`source_ppp_2005` should be numeric") |>
    validate_if(is.numeric(datalevel),
                description = "`datalevel` should be numeric") |>
    validate_cols(in_set(c(0, 1, 2)),
                  datalevel, description = "`datalevel` values within range") |>
    validate_if(is.numeric(ppp_domain),
                description = "`ppp_domain` should be numeric") |>
    validate_cols(in_set(c(1, 2)),
                  ppp_domain, description = "`ppp_domain` values within range") |>
    validate_if(is.numeric(ppp_domain_value),
                description = "`ppp_domain_value` should be numeric") |>
    validate_cols(in_set(c(1, 2)),
                  ppp_domain_value, description = "`ppp_domain_value` values within range") |>
    validate_if(is.numeric(oldicp2005),
                description = "`oldicp2005` should be numeric") |>
    validate_if(is.numeric(oldicp2011),
                description = "`oldicp2011` should be numeric") |>
    validate_if(is.character(Seriesname),
                description = "`Seriesname` should be character") |>
    validate_if(is.character(note_may192020),
                description = "`note_may192020` should be character") |>
    # validate_if(is.character(note_ppp_2017_v1_v2),
    #             description = "`note_ppp_2017_v1_v2` should be character") |>
    validate_cols(not_na, code, CoverageType, datalevel,
                  description = "no missing values in key variables") |>
    validate_if(assertr::is_uniq(code, CoverageType, datalevel),
                description = "no duplicate records in key variables") |>
    add_results(report)

  validation_record <- get_results(report, unnest = FALSE) |>
    setDT()

  if (any(validation_record[["type"]] == "error")){
    get_error_validation(validation_record, detail)
  }

}
