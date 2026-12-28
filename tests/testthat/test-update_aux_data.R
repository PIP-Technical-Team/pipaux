test_that("every table has a complete list of calculation functions", {
  expect_equal(nrow(aux_code_check()), 0L)
  before <- vapply(names(.AUX_INPUTS), aux_code_hash, "")
  testthat::local_mocked_bindings(
    days_in_month = function(...) 31, .package = "pipaux"
  )
  after <- vapply(names(.AUX_INPUTS), aux_code_hash, "")
  expect_setequal(names(before)[before != after], c("gdp", "pce"))
})

test_that("stamp follows parent versions and skips an equal result next time", {
  fake <- local_aux_release()
  result <- withVisible(update_aux_measures("countries"))
  expect_false(result$visible)
  expect_named(result$value, c("measure", "status", "reason", "msg", "version_id"))
  expect_identical(result$value$measure, c("country_list", "pfw", "countries"))
  expect_true(all(result$value$status == "built"))
  fake$input$country_list[1, country_name := "Changed"]
  expect_identical(aux_pending("pfw")$measure, "pfw")
  changed <- update_aux_measures("countries")
  expect_identical(changed$status, c("built", "unchanged", "built"))
  expect_identical(changed$version_id[2], result$value$version_id[2])
  expect_true(all(update_aux_measures("countries")$status == "skipped"))
  expect_equal(nrow(aux_pending("countries")), 0L)
})

test_that("a missing or outdated release branch is updated before any file query", {
  fake <- local_aux_release()
  fake$missing <- "aux_pfw"
  fake$outdated <- "aux_cpi"
  result <- update_aux_measures(c("pfw", "cpi"))
  expect_true(all(result$status == "built"))
  events <- fake$events
  expect_setequal(grep("^sync", events, value = TRUE),
                  c("sync aux_pfw", "sync aux_cpi"))
  expect_lt(max(grep("^sync", events)), min(grep("^tree", events)))
  expect_false("check Class" %in% events)
  expect_identical(sum(events == "tree Class"), 1L)
  expect_identical(fake$reads$country_list$branch, "master")
  fake$events <- character()
  expect_true(all(update_aux_measures("pfw")$status == "skipped"))
  expect_false(any(startsWith(fake$events, "read")))
})

test_that("a refused branch blocks only its own chain and is logged", {
  fake <- local_aux_release()
  fake$refused <- fake$missing <- "aux_pfw"
  result <- update_aux_measures(c("countries", "cpi"))
  expect_equal(result[measure == "cpi", status], "built")
  expect_setequal(result[status == "blocked", measure], c("pfw", "countries"))
  expect_false("read aux_pfw" %in% fake$events)
  expect_match(result[measure == "pfw", msg], "refused")
  log <- pipfun::log_get("pipaux_update_log")
  expect_equal(nrow(log), nrow(result))
  expect_setequal(vapply(log[event == "error", logmeta], `[[`, "", "measure"),
                  c("pfw", "countries"))
  expect_error(update_aux_measures(c("countries", "ppp"), halt_on_dep_fail = TRUE),
               "pfw")
  expect_equal(nrow(stamp::st_versions("ppp_vintage.qs2", alias = "aux")), 1L)
})

test_that("aux_fun shares the planned owner, repository and tag with the read", {
  fake <- local_aux_release()
  expect_warning(
    result <- aux_fun("indicators", owner = "example", repo = "alternative",
                      tag = "snapshot", processed = new.env()),
    "processed"
  )
  expect_equal(result$status, "built")
  expect_identical(fake$tree, c("example", "alternative", "snapshot"))
  read <- fake$reads$indicators
  expect_identical(c(read$owner, read$repo, read$branch), fake$tree)
  expect_identical(read$tag, "snapshot")
  expect_false(any(startsWith(fake$events, "check")))
  expect_error(update_aux_measures("unknown"), "Unknown measure")
})

test_that("a missing PFW country is named, and review alone cannot retry", {
  fake <- local_aux_release()
  original <- fake$input$country_list
  fake$input$country_list <- original[1]
  withr::local_options(pipaux.detail.raw = TRUE, pipaux.detail.output = TRUE)
  bad <- update_aux_measures("countries")
  expect_identical(bad$status, c("built", "failed", "blocked"))
  expect_match(bad[measure == "pfw", msg], "BBB")
  expect_identical(nrow(stamp::st_versions("pfw.qs2", alias = "aux")), 0L)
  expect_error(pipload::pip_read("pfw.qs2", alias = "aux"))
  expect_true(getOption("pipaux.detail.raw"))
  review <- update_aux_measures("pfw", reviewed = "pfw")
  expect_identical(review$reason[2], "review_change_required")
  fake$input$country_list <- original
  expect_equal(update_aux_measures("pfw")$reason[2], "review_required")
  expect_equal(update_aux_measures("pfw", reviewed = "pfw")$status[2], "built")
})

test_that("a stale GitHub read inside purrr::map is retried without review", {
  fake <- local_aux_release()
  fake$old <- "aux_cp"
  testthat::local_mocked_bindings(
    aux_cp_clean = function(x, file_names) list(charts = x),
    .package = "pipaux"
  )
  first <- update_aux_measures("cp")
  expect_equal(first$status, "failed")
  expect_match(first$msg, "another copy")
  expect_identical(nrow(stamp::st_versions("cp.qs2", alias = "aux")), 0L)
  expect_error(pipload::pip_read("cp.qs2", alias = "aux"))
  fake$old <- NULL
  second <- update_aux_measures("cp")
  expect_equal(second$reason, "external_retry")
  expect_equal(second$status, "built")
  expect_equal(sum(fake$events == "tree aux_cp"), 2L)
})

test_that("preview includes unreadable inputs and changes no files or logs", {
  fake <- local_aux_release()
  update_aux_measures("countries")
  fake$events <- character()
  fake$offline <- "aux_pfw"
  fake$missing <- "aux_pfw"
  before <- aux_files_now(fake$store)
  log <- copy(pipfun::log_get("pipaux_update_log"))
  pending <- aux_pending(c("pfw", "countries"))
  expect_named(pending, c("measure", "status", "reason"))
  expect_identical(pending$measure, c("pfw", "countries"))
  expect_identical(pending$reason, c("input_unreachable", "failed_parent"))
  expect_true(all(pending$status == "blocked"))
  expect_identical(aux_files_now(fake$store), before)
  expect_identical(log, pipfun::log_get("pipaux_update_log"))
  expect_true(all(startsWith(fake$events, "tree")))
  expect_identical(aux_pending("pfw")$measure, "pfw")
})

test_that("a table that waited and then ran with equal rows is current", {
  fake <- local_aux_release()
  update_aux_measures("pfw")
  fake$offline <- "aux_pfw"
  fake$input$country_list[1, country_name := "Other"]
  expect_equal(update_aux_measures("pfw")$status[2], "blocked")
  fake$offline <- NULL
  expect_equal(update_aux_measures("pfw")$status[2], "unchanged")
  expect_equal(nrow(aux_pending("pfw")), 0L)
})

test_that("a missing release folder cannot cause writes to an earlier release", {
  fake <- local_aux_release()
  update_aux_measures("pfw")
  before <- aux_files_now(fake$store)
  fake$no_folder <- TRUE
  fake$events <- character()
  fake$input$country_list[1, country_name := "Other"]
  testthat::local_mocked_bindings(
    get_wrk_release = function(...) list(release = "21000101", identity = "TEST"),
    .package = "pipfun"
  )
  expect_error(update_aux_measures("pfw", log_save = TRUE), "no folder")
  expect_length(fake$events, 0)
  expect_identical(aux_files_now(fake$store), before)
})

test_that("manual PPP keeps both tables together and naming PPP builds both", {
  fake <- local_aux_release()
  update_aux_measures("country_list")
  other <- withr::local_tempdir()
  stamp::st_init(other, alias = "other", verbose = FALSE)
  fake$input$ppp <- make_valid_ppp_raw_fixture(add_v2_2017 = TRUE)
  saved <- aux_ppp("update", alias = "other")
  expect_identical(saved$version_id, stamp::st_latest("ppp.qs2", alias = "other"))
  vintages <- pipload::pip_read("ppp_vintage.qs2", alias = "other")
  expect_setequal(vintages[ppp_year == 2017, ppp_rv], c("v1", "v2"))
  expect_identical(nrow(stamp::st_versions("ppp_vintage.qs2", alias = "aux")), 0L)
  result <- update_aux_measures("ppp")
  expect_identical(result[status == "built", measure], c("ppp", "ppp_vintage"))
  expect_identical(pipload::pip_read("ppp_vintage.qs2", alias = "aux")$ppp_rv,
                   vintages$ppp_rv)
})

test_that("GDP is saved without a text round trip before copying", {
  fake <- local_aux_release()
  inputs <- .AUX_INPUTS
  inputs$gdp$parents <- NULL
  fake$refused <- "aux_gdp"
  testthat::local_mocked_bindings(
    .AUX_INPUTS = inputs,
    aux_gdp_update = function(...) {
      data.table(country_code = "AAA", reporting_level = "national",
                 year = 2000, gdp = 1 / 3)
    },
    .package = "pipaux"
  )
  result <- update_aux_measures("gdp")
  expect_equal(result$status, "built")
  expect_match(result$msg, "GitHub")
  expect_true(fake$saved)
  expect_identical(pipload::pip_read("gdp.qs2", alias = "aux")$gdp, 1 / 3)
  expect_identical(fake$copy$gdp, 1 / 3)
  expect_identical(update_aux_measures("gdp")$status, "skipped")
  expect_identical(grep("aux_gdp", fake$events, value = TRUE), "copy aux_gdp")
  expect_equal(sum(fake$events == "tree aux_sna"), 2L)
})

test_that("a GDP saved just before its record was lost still sends its copy", {
  fake <- local_aux_release()
  inputs <- .AUX_INPUTS
  inputs$gdp$parents <- NULL
  testthat::local_mocked_bindings(
    .AUX_INPUTS = inputs,
    aux_gdp_update = function(...) {
      data.table(country_code = "AAA", reporting_level = "national",
                 year = 2000, gdp = 2)
    },
    .package = "pipaux"
  )
  local({
    testthat::local_mocked_bindings(
      .st_execution_success = function(...) stop("drive lost"),
      .package = "stamp"
    )
    expect_identical(update_aux_measures("gdp")$status, "failed")
  })
  expect_null(fake$copy)
  expect_identical(update_aux_measures("gdp")$status, "unchanged")
  expect_identical(fake$copy$gdp, 2)
})

test_that("a GDP made again with the same result sends no second copy", {
  fake <- local_aux_release()
  inputs <- .AUX_INPUTS
  inputs$gdp$parents <- "country_list"
  testthat::local_mocked_bindings(
    .AUX_INPUTS = inputs,
    aux_gdp_update = function(...) {
      data.table(country_code = "AAA", reporting_level = "national",
                 year = 2000, gdp = 2)
    },
    .package = "pipaux"
  )
  copies <- function() sum(fake$events == "copy aux_gdp")
  gdp <- function() update_aux_measures("gdp")[measure == "gdp", status]
  expect_identical(gdp(), "built")
  expect_identical(copies(), 1L)
  fake$input$country_list[1, country_name := "renamed"]
  expect_identical(gdp(), "unchanged")
  expect_identical(copies(), 1L)
})

test_that("a record that cannot be read is reported, not taken for the first", {
  fake <- local_aux_release()
  testthat::local_mocked_bindings(
    st_execution_info = function(...) list(state = "invalid", outcome = NULL),
    .package = "stamp"
  )
  expect_error(aux_first_record("gdp", "aux"), "cannot be read")
})

test_that("a second refusal to write leaves unrelated tables free to run", {
  fake <- local_aux_release()
  save <- stamp::st_save
  record <- stamp::st_record_outcome
  fake$locked <- TRUE
  testthat::local_mocked_bindings(
    st_save = function(x, file, ...) {
      if (fake$locked && basename(file) == "regions.qs2") stop("drive lost")
      save(x, file, ...)
    },
    st_record_outcome = function(path, outcome, request, failure, ...) {
      fake$failure <- failure
      if (fake$locked) stop("still locked")
      record(path, outcome, request, failure, ...)
    },
    .package = "stamp"
  )
  first <- update_aux_measures("regions")
  expect_identical(first$status, c("built", "failed"))
  expect_identical(aux_pending("regions")$reason, "unknown_failure")
  expect_null(fake$failure)
  second <- update_aux_measures(c("regions", "pfw"))
  expect_identical(second[measure == "regions", status], "blocked")
  expect_identical(second[measure == "regions", reason], "publication_failed")
  expect_identical(second[measure == "pfw", status], "built")
  expect_identical(fake$failure, list(class = "external", message = "drive lost"))
  fake$locked <- FALSE
  third <- update_aux_measures("regions")
  expect_identical(third$status[2], "built")
  expect_identical(third$reason[2], "external_retry")
})

test_that("an undeclared parent or source is never read", {
  fake <- local_aux_release()
  inputs <- .AUX_INPUTS
  inputs$countries$parents <- "country_list"
  inputs$pfw$files <- raw("ppp.csv")
  testthat::local_mocked_bindings(.AUX_INPUTS = inputs, .package = "pipaux")
  result <- update_aux_measures(c("countries", "pfw"))
  expect_setequal(result[status == "failed", measure], c("countries", "pfw"))
  expect_match(result[status == "failed", msg], "does not name")
  expect_false("read aux_pfw" %in% fake$events)
})

test_that("missing_data uses this run's years across a change of year", {
  fake <- local_aux_release()
  fake$year <- 2003L
  fake$asked <- 0L
  inputs <- missing_data_inputs()
  definitions <- .AUX_INPUTS
  definitions$missing_data$parents <- NULL
  testthat::local_mocked_bindings(
    .AUX_INPUTS = definitions,
    aux_ref_years = function() {
      fake$asked <- fake$asked + 1L
      1981:fake$year
    },
    load_table = function(measure, ...) copy(inputs[[measure]]),
    .package = "pipaux"
  )
  expect_identical(update_aux_measures("missing_data")$status, "built")
  expect_identical(fake$asked, 1L)
  years <- function() {
    x <- pipload::pip_read("missing_data.qs2", alias = "aux")
    as.integer(x[country_code == "EEE", year])
  }
  expect_identical(years(), 1981:2003)
  fake$year <- 2004L
  expect_identical(update_aux_measures("missing_data")$status, "built")
  expect_identical(fake$asked, 2L)
  expect_identical(years(), 1981:2004)
})

test_that("GDM uses only the grouped inventory rows read during planning", {
  fake <- local_aux_release()
  # One welfare type per grouped survey, as in the GDM fixtures.
  fake$input$pfw[, `:=`(survname = "SURV", oth_welfare1_type = "")]
  fake$asked <- 0L
  fake$rows <- data.table(
    country_code = c("AAA", "BBB", "CCC"), survey_acronym = "SURV",
    surveyid_year = c(2010, 2011, 2012), module = c("pc-group", "PC-GROUP", "ALL"),
    vermast = "V01", veralt = "V01", filename = c("a.dta", "b.dta", "c.dta")
  )
  withr::local_options(pipfun.main_dir = fake$store)
  testthat::local_mocked_bindings(
    read_fst = function(...) {
      fake$asked <- fake$asked + 1L
      copy(fake$rows)
    },
    .package = "fst"
  )
  result <- update_aux_measures("gdm")
  expect_identical(result[measure == "gdm", status], "built")
  expect_identical(fake$asked, 1L)
  read_ids <- function() pipload::pip_read("gdm.qs2", alias = "aux")$survey_id
  expect_identical(read_ids(), c("A", "B"))
  fake$rows[3, filename := "other.dta"]
  expect_equal(nrow(aux_pending("gdm")), 0L)
  fake$rows[1, filename := "revised.dta"]
  expect_identical(update_aux_measures("gdm")$status[3], "built")
  expect_identical(fake$asked, 3L)
  expect_identical(read_ids(), c("REVISED", "B"))
})

test_that("on Windows, where stamp writes addresses in lower case, tables keep their names", {
  skip_on_os("linux") # the rule needs a disk that ignores capitals
  fake <- local_aux_release()
  testthat::local_mocked_bindings(
    .st_normalize_path = function(path) tolower(as.character(fs::path_norm(path))),
    .package = "stamp"
  )
  first <- update_aux_measures("countries")
  expect_identical(first$measure, c("country_list", "pfw", "countries"))
  fake$input$pfw[1, year := 2012]
  expect_identical(aux_pending("pfw")$measure, "pfw")
  fake$input$pfw[1, code := "ZZZ"]
  bad <- update_aux_measures("countries")
  expect_identical(bad[status != "skipped", measure], c("pfw", "countries"))
})

test_that("the order of the sources and functions is the same in any language", {
  fake <- local_aux_release()
  aux_use_release()
  sha <- c("o/aux_sna@b:sna.csv" = "1", "o/aux_sna@b:sna_metadata.csv" = "2")
  codes <- function(locale) {
    withr::local_locale(c(LC_COLLATE = locale))
    lapply(names(.AUX_INPUTS), aux_request, input = list(), sources = sha,
           values = 1)
  }
  other <- tryCatch(codes("en_US.UTF-8"), warning = function(w) NULL)
  skip_if(is.null(other), "no en_US.UTF-8 here")
  expect_identical(codes("C"), other)
})

test_that("fiscal months are English in any session", {
  withr::local_locale(c(LC_TIME = "C"))
  expect_identical(get_month_number(month.name), as.numeric(1:12))
  expect_identical(get_month_number(c("jul", "JULY", "Junk", "Marketing")),
                   c(7, 7, NA, NA))
  expect_identical(days_in_month(c("February", "July", NA), c(2024, 2023, 2020)),
                   c(29, 31, NA_real_))
})

test_that("an older saved CPI cannot hide a failed correction in the preview", {
  fake <- local_aux_release()
  first <- update_aux_measures("cpi")
  expect_identical(first$status[2], "built")
  fake$input$cpi[1, code := NA_character_]
  expect_identical(update_aux_measures("cpi")$status[2], "failed")
  expect_identical(stamp::st_latest("cpi.qs2", alias = "aux"), first$version_id[2])
  expect_identical(aux_pending("cpi")$status, "blocked")
})

test_that("an alias from another release cannot receive the update log", {
  fake <- local_aux_release()
  other <- withr::local_tempdir()
  stamp::st_init(other, alias = "old", verbose = FALSE)
  testthat::local_mocked_bindings(
    get_pip_aliases = function(folder, ...) {
      if (folder == "aux_data") "aux" else "old"
    },
    .package = "pipfun"
  )
  before <- aux_files_now(other)
  expect_error(update_aux_measures("pfw", log_save = TRUE), "Alias")
  expect_identical(aux_files_now(other), before)
  expect_length(fake$events, 0L)
})

test_that("the years of missing_data follow the rule of pipfun", {
  expect_identical(aux_ref_years(), pipfun::pip_create_globals()$PIP_REF_YEARS)
})

test_that("a damaged sibling proof blocks only that measure and its children", {
  fake <- local_aux_release()
  first <- update_aux_measures(c("regions", "countries"))
  expect_true(all(first$status == "built"))

  pfw_vdir <- stamp:::.st_version_dir(
    "pfw.qs2",
    first[measure == "pfw", version_id],
    alias = "aux"
  )
  fs::dir_delete(pfw_vdir)

  pending <- aux_pending(c("regions", "pfw", "countries"))
  expect_identical(pending$measure, c("pfw", "countries"))
  expect_identical(pending$status, c("blocked", "blocked"))
  expect_identical(pending$reason, c("invalid_state", "failed_parent"))

  fake$input$country_list[1, region := "Updated"]
  second <- update_aux_measures(c("regions", "countries"))
  expect_identical(second[measure == "regions", status], "built")
  expect_identical(second[measure == "pfw", status], "blocked")
  expect_identical(second[measure == "pfw", reason], "invalid_state")
  expect_identical(second[measure == "countries", status], "blocked")
  expect_identical(second[measure == "countries", reason], "failed_parent")
})

