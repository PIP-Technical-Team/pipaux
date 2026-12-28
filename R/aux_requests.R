# What each table is made from. stamp decides from this what is made again.
#
# parents: tables of this package that the function reads.
# files:   files on GitHub that it reads, by default from the release branch of
#          aux_<measure>. See raw().
# values:  other inputs that change the result, read when the plan is made.
# The code is an input too: .AUX_CODE.
raw <- function(file, repo = NULL, owner = NULL, branch = NULL) {
  list(list(file = file, repo = repo, owner = owner, branch = branch))
}

.CLASS_FILE <- raw("OutputData/CLASS.dta", "Class", "GPID-WB", "master")
.SNA_FILES  <- raw(c("sna.csv", "sna_metadata.csv"), "aux_sna")
.this_year  <- \() format(Sys.Date(), "%Y")

.AUX_INPUTS <- list(
  cp            = list(files = raw(c(
    paste0("indicator_values_country_", c(
      "chart4", "KI1", "chart1_chart2_KI2_data", "chart1_chart2_KI2_ID",
      "chart5", "chart3", "chart6_KI4", "KI5_KI6_KI7", "chart5_venn_mrv"
    ), ".csv"),
    "flat_cp.dta", "flat_shp.dta"
  ))),
  metaregion    = list(files = raw("metaregion.csv")),
  npl           = list(files = raw("npl.dta")),
  sna           = list(files = raw("sna.csv")),
  income_groups = list(files = .CLASS_FILE),
  indicators    = list(files = raw("indicators.csv")),
  dictionary    = list(files = raw("dictionary.csv")),
  nan           = list(files = raw("nan.csv", owner = "PIP-Technical-Team")),
  wdi           = list(files = raw("wdi.csv")),
  maddison      = list(files = raw("maddison.csv")),
  censoring     = list(files = raw(c("countries.csv", "regions.csv"))),
  country_list  = list(files = .CLASS_FILE),
  pfw           = list(files = raw("pfw.dta"), parents = "country_list"),
  ppp           = list(files = raw("ppp.csv"), parents = "country_list",
                       values = \() getOption("pipaux.pppyear")),
  ppp_vintage   = list(parents = "ppp"),
  cpi           = list(files = raw("cpi.csv"), parents = "country_list",
                       values = \() getOption("pipaux.cpivar")),
  pop           = list(files = raw(c("pop.xlsx", "spop.csv")),
                       parents = "country_list", values = "year"),
  weo           = list(files = raw("weo.csv"), parents = "pop",
                       values = "year"),
  regions       = list(parents = "country_list"),
  gdm           = list(files = raw("gdm.csv"),
                       parents = c("country_list", "pfw"),
                       values = \() gdm_inventory_rows()),
  metadata      = list(files = raw("metadata.csv"), parents = "pfw"),
  countries     = list(parents = c("country_list", "pfw")),
  pce           = list(files = .SNA_FILES, parents = c("country_list", "wdi")),
  # aux_gdp on GitHub is a copy of the result, never an input
  gdp           = list(files = c(.SNA_FILES, raw("nan.csv", "aux_nan",
                                                 "PIP-Technical-Team")),
                       parents = c("country_list", "maddison", "wdi", "weo")),
  missing_data  = list(parents = c("country_list", "gdp", "income_groups",
                                   "pce", "pfw", "pop"),
                       values = "years")
)

# The calculation uses the exact value that was hashed. A direct call
# evaluates its own default instead.
aux_value <- function(default) {
  if (is.null(.pipaux$collect)) default else .pipaux$collect$value_input
}

# The years of missing_data. pipfun has the rule; ask it at each run, because
# `gls` keeps the years of the day on which pipaux was installed.
aux_ref_years <- \() pipfun::pip_create_globals()$PIP_REF_YEARS

aux_branch <- function() {
  release <- get_from_auxenv("wrk_release")
  paste0(release$release, "_", release$identity)
}

# A repository override applies to the requested table's own source only.
# Shared files such as Class and the special accounts keep their addresses.
aux_sources <- function(measure, inputs = .AUX_INPUTS, args = list()) {
  rbindlist(lapply(inputs[[measure]]$files, function(x) {
    out <- data.table(
      owner  = x$owner %||% args$owner %||% getOption("pipfun.ghowner"),
      repo   = x$repo %||% args$repo %||% paste0("aux_", measure),
      branch = x$branch %||% args$tag %||% aux_branch(),
      file   = x$file
    )
    requested_repo <- x$repo %||% paste0("aux_", measure)
    requested_branch <- x$branch %||% aux_branch()
    out[, key := source_key(owner, repo, branch, file)]
    out[, read_key := source_key(owner, requested_repo, requested_branch, file)][]
  }))
}

# Finish all branch updates before asking for any file identities.
aux_sync_branches <- function(files, verbose) {
  release <- aux_branch()
  repos <- unique(files[branch == release, .(owner, repo)])
  failed <- character()
  for (i in seq_len(nrow(repos))) {
    owner <- repos$owner[i]
    repo <- repos$repo[i]
    error <- tryCatch({
      check <- check_github_status(
        sub("^aux_", "", repo), repo, owner, release, verbose
      )
      if (is.na(check$update_gh)) rlang::abort(check$reason)
      if (check$update_gh) {
        pipfun::sync_release_branch(
          owner = owner, repo = repo, ref_branch = "DEV",
          target_branch = release, verbose = verbose
        )
      }
      NULL
    }, error = identity)
    if (!is.null(error)) {
      failed[paste(owner, repo)] <- conditionMessage(error)
    }
  }
  return(failed)
}

# One query per branch. A missing file or an unreachable repository affects
# only the requests that need it.
aux_source_state <- function(files, update, verbose) {
  if (!nrow(files)) return(list(sha = character(), failed = character()))
  failed <- if (update) aux_sync_branches(files, verbose) else character()
  files[, sha := {
    tree <- if (!paste(.BY$owner, .BY$repo) %in% names(failed)) {
      tryCatch(
        gh::gh("/repos/{owner}/{repo}/git/trees/{branch}", recursive = "1",
               owner = .BY$owner, repo = .BY$repo, branch = .BY$branch)$tree,
        error = function(e) NULL
      )
    }
    paths <- vapply(tree, `[[`, "", "path")
    shas  <- vapply(tree, `[[`, "", "sha")
    shas[match(file, paths)]
  }, by = .(owner, repo, branch)]
  return(list(sha = stats::setNames(files$sha, files$key), failed = failed))
}

# The pipaux functions that each aux_ function calls and that change its result
# or stop it. aux_code_check() compares this list with the code, in a test.
.AUX_CODE <- list(
  cp = c(
    "aux_cp_clean",
    "aux_cp_update",
    "clean_cp_names"
  ),
  npl = c(
    "npl_validate_output",
    "npl_validate_raw"
  ),
  income_groups = c(
    "incgroup_validate_output"
  ),
  wdi = c(
    "aux_wdi_update",
    "wdi_validate_raw"
  ),
  maddison = c(
    "mpd_validate_raw"
  ),
  country_list = c(
    "aux_country_list_update",
    "cl_validate_raw"
  ),
  pfw = c(
    "aux_pfw_clean",
    "aux_pfw_update",
    "pfw_validate_output",
    "pfw_validate_raw"
  ),
  ppp_vintage = "save_ppp_vintages",
  ppp = c(
    "save_ppp_vintages",
    "aux_ppp_clean",
    "aux_ppp_update",
    "ppp_validate_output",
    "ppp_validate_raw"
  ),
  cpi = c(
    "aux_cpi_clean",
    "aux_cpi_update",
    "cpi_validate_output",
    "cpi_validate_raw"
  ),
  pop = c(
    "aux_pop_update",
    "clean_from_wide",
    "clean_names_from_wide",
    "pop_validate_output",
    "popmain_validate_raw",
    "spop_validate_raw"
  ),
  weo = c(
    "aux_weo_clean",
    "chain_val",
    "weo_validate_output",
    "weo_validate_raw"
  ),
  gdm = c(
    "aux_gdm_update",
    "gdm_newest_version",
    "gdm_inventory_rows",
    "gdm_validate_output",
    "gdm_validate_raw"
  ),
  metadata = c(
    "aux_metadata_update",
    "metadata_validate_output",
    "metadata_validate_raw"
  ),
  pce = c(
    "aux_pce_update",
    "days_in_month",
    "get_month_number",
    "pce_validate_output",
    "sna_fy_validate_raw",
    "sna_validate_raw"
  ),
  gdp = c(
    "aux_gdp_update",
    "chain_val",
    "days_in_month",
    "gdp_validate_output",
    "get_month_number",
    "sna_validate_raw"
  )
)

aux_code_hash <- function(measure, ns = asNamespace("pipaux")) {
  # "radix": the same order in every language, or the hash would differ
  functions <- sort(c(paste0("aux_", measure), .AUX_CODE[[measure]]),
                    method = "radix")
  hashes    <- vapply(functions, \(f) {
    # stamp joins several spaces into one, also inside a text
    text <- c(deparse(formals(get(f, ns))), deparse(body(get(f, ns))))
    hash_code(chartr(" ", "\001", text))
  }, character(1))
  hash_code(paste(functions, hashes))
}

# Saving, reading addresses and reports do not change a table
.AUX_NOT_CODE <- c(
  "pip_aux_save", "save_aux_to_gh", "get_from_auxenv", "hash_code",
  "data_validation_report", "get_error_validation", "gdm_inventory_path",
  "load_source", "load_table", "aux_value", "aux_ref_years", ".this_year"
)

# The functions that an aux_ function calls and .AUX_CODE does not name, or the
# reverse. No rows: complete. What it reads is checked while it runs.
aux_code_check <- function(ns = asNamespace("pipaux")) {
  rbindlist(lapply(names(.AUX_INPUTS), function(measure) {
    main <- paste0("aux_", measure)
    seen <- character()
    todo <- main
    while (length(todo) > 0L) {
      seen  <- c(seen, todo)
      calls <- unique(unlist(lapply(todo, \(f) all.names(body(get(f, ns))))))
      calls <- setdiff(calls, c(seen, .AUX_NOT_CODE, "%>%"))
      todo  <- calls[vapply(calls, exists, logical(1), envir = ns,
                            mode = "function", inherits = FALSE)]
    }
    missed <- setdiff(seen, c(main, .AUX_CODE[[measure]]))
    extra  <- setdiff(.AUX_CODE[[measure]], seen)
    data.table(measure = rep(measure, length(c(missed, extra))),
               name    = c(missed, extra),
               problem = rep(c("not in the list", "not in the code"),
                             c(length(missed), length(extra))))
  }))
}

# The last run of a table that was not merely blocked, or NULL
aux_last_run <- function(measure, alias) {
  path <- aux_table_path(measure)
  info <- stamp::st_execution_info(path, alias = alias)
  if (identical(info$state, "invalid")) {
    cli::cli_abort("The record of {.val {measure}} is invalid ({info$reason}).")
  }
  run <- info$outcome
  while (!is.null(run) && run$outcome == "blocked") {
    if (is.null(run$previous_id)) return(NULL)
    info <- stamp::st_execution_info(
      path, receipt_id = run$previous_id, alias = alias
    )
    if (identical(info$state, "invalid")) {
      cli::cli_abort(
        "The record of {.val {measure}} is invalid ({info$reason})."
      )
    }
    run <- info$outcome
  }
  run
}

# Is the last record of a table the first one of its version? It is also for an
# "unchanged" table when the drive was lost after a save and before its record:
# the copy of that save has not gone out.
aux_first_record <- function(measure, alias) {
  path <- aux_table_path(measure)
  info <- stamp::st_execution_info(path, alias = alias)
  if (identical(info$state, "invalid") || is.null(info$outcome)) {
    cli::cli_abort("The record of {.val {measure}} cannot be read.")
  }
  last <- info$outcome
  earlier <- last$previous_id
  while (!is.null(earlier)) {
    prev <- stamp::st_execution_info(
      path, receipt_id = earlier, alias = alias
    )
    if (identical(prev$state, "invalid") || is.null(prev$outcome)) {
      cli::cli_abort("The record of {.val {measure}} cannot be read.")
    }
    run <- prev$outcome
    if (startsWith(run$outcome, "success_")) {
      return(!identical(run$output$version_id, last$output$version_id))
    }
    earlier <- run$previous_id
  }
  TRUE
}

aux_table_path <- \(measure) {
  as.character(fs::path(get_from_auxenv("aux_data_path"), measure, ext = "qs2"))
}

# The table of an address. Compare names, not addresses: on Windows stamp
# gives them back in lower case.
aux_table_name <- \(path) {
  as.character(fs::path_ext_remove(fs::path_file(path)))
}

# The measures and everything they are made from, inputs first
aux_with_inputs <- function(measures, inputs = .AUX_INPUTS) {
  ordered <- character()
  visit <- function(measure) {
    if (measure %in% ordered) return(invisible())
    for (parent in inputs[[measure]]$parents) visit(parent)
    ordered <<- c(ordered, measure)
  }
  for (measure in measures) visit(measure)
  ordered
}

# The first request format hashed the value twice. Preserve that component
# only if the same value reproduces the entire saved digest. New inputs use
# the portable representation on every machine.
aux_value_hash <- function(values, previous) {
  current <- stamp::st_hash_obj(values, method = "obj-v2")
  if (is.null(previous) || identical(hash_code(current), previous)) {
    return(current)
  }
  legacy <- stamp:::.st_legacy_hashes(values)
  matched <- which(vapply(legacy, hash_code, character(1)) == previous)
  if (length(matched)) legacy[[matched[[1L]]]] else current
}

aux_request <- function(measure, input, sources, values, last = NULL) {
  component <- function(x) {
    list(hash = hash_code(x), algorithm = "siphash13", schema = "pipaux-1")
  }
  previous <- last$request$components$values$hash
  files <- sort(names(sources) %||% character(), method = "radix")
  list(
    schema  = 1L,
    path    = aux_table_path(measure),
    root    = length(input$parents) == 0L,
    # stamp fills in the version of each parent
    parents = lapply(input$parents,
                     \(p) list(path = aux_table_path(p), version_id = NULL)),
    required_components = c("calculation", "files", "values"),
    components = list(
      calculation = component(aux_code_hash(measure)),
      files       = component(c("files", paste(files, sources[files]))),
      values      = component(aux_value_hash(values, previous))
    ),
    semantic_schema = NULL,
    semantic        = list(),
    format          = "qs2"
  )
}

# stamp calls this for each table that must be made. The aux_ function runs as
# always, but pip_aux_save() hands over the table and stamp saves it, with the
# versions of its parents.
aux_builder <- function(args, files, values, published) {
  function(path, parents) {
    measure <- aux_table_name(path)
    fun <- get(paste0("aux_", measure), envir = asNamespace("pipaux"))
    # Collecting validation details must never let an invalid table through.
    old <- options(pipaux.detail.raw = FALSE, pipaux.detail.output = FALSE)
    on.exit({
      options(old)
      rlang::env_unbind(.pipaux, "collect")
    }, add = TRUE)
    .pipaux$collect <- list(
      id = measure, files = files[[measure]], value_input = values[[measure]],
      parents = stats::setNames(vapply(parents, `[[`, "", "version_id"),
                         vapply(parents, \(p) aux_table_name(p$path), ""))
    )
    call_args <- args[names(args) %in% names(formals(fun))]
    tryCatch(
      do.call(fun, call_args),
      error = function(e) {
        # load_source() and load_table() name every failed read. Look through
        # the errors that wrap it, as purrr::map() does.
        external <- rlang::cnd_inherits(e, "stamp_external_failure")
        rlang::abort(
          conditionMessage(e),
          class = if (external) "stamp_external_failure" else
            "stamp_deterministic_failure"
        )
      }
    )
    value <- .pipaux$collect$value
    if (is.null(value)) {
      rlang::abort("The function saved no table.",
                   class = "stamp_deterministic_failure")
    }
    if (!is.null(.pipaux$collect$publish)) {
      published[[measure]] <- .pipaux$collect$publish
    }
    return(value)
  }
}

# Every calculation error has a class. Only stamp's save can leave an
# unknown failure. Name it before planning so stamp can retry the save.
aux_previous_failure <- function(measure, alias, request, reviewed, last) {
  if (identical(last$outcome, "failed_unknown")) {
    stamp::st_record_outcome(
      request$path, "failed", last$request, alias = alias,
      failure = list(class = "external", message = last$failure$message)
    )
  } else if (identical(last$outcome, "failed_deterministic") &&
             measure %in% reviewed) {
    request$review <- list(outcome_id = last$id)
  }
  return(request)
}

# Without update arguments this is a read-only plan. Keep unavailable
# requests in the result, even when no request can be sent to stamp.
aux_plan <- function(measures, inputs, args = NULL, reviewed = character()) {
  aux_use_release()
  alias <- get_from_auxenv("aux_alias")
  update <- !is.null(args)
  ordered <- aux_with_inputs(measures, inputs)
  files <- lapply(stats::setNames(ordered, ordered), function(m) {
    options <- args
    if (!m %in% measures) options$repo <- NULL
    aux_sources(m, inputs, options)
  })
  state <- aux_source_state(unique(rbindlist(files)), update, args$verbose)
  year <- .this_year()
  requests <- list()
  values <- list()
  waiting <- data.table(
    measure = character(), status = character(), reason = character(),
    msg = character(), version_id = character()
  )
  for (m in ordered) {
    input <- inputs[[m]]
    sources <- state$sha[files[[m]]$key]
    if (length(sources)) files[[m]][, sha := unname(sources)]
    reason <- NULL
    msg <- NA_character_
    if (any(input$parents %in% waiting$measure)) {
      reason <- "failed_parent"
    } else if (anyNA(sources) || any(!nzchar(sources))) {
      reason <- "input_unreachable"
      missing <- files[[m]][is.na(sha) | !nzchar(sha)]
      errors <- state$failed[paste(missing$owner, missing$repo)]
      msg <- paste(c(missing$key, unique(errors[!is.na(errors)])), collapse = " ")
    } else {
      value <- tryCatch({
        if (identical(input$values, "year")) year
        else if (identical(input$values, "years")) aux_ref_years()
        else if (is.function(input$values)) input$values()
      }, error = identity)
      if (inherits(value, "error")) {
        reason <- "input_unreachable"
        msg <- conditionMessage(value)
      } else {
        values[[m]] <- value
        last <- tryCatch(aux_last_run(m, alias), error = identity)
        if (inherits(last, "error")) {
          reason <- "invalid_state"
          msg <- conditionMessage(last)
        } else {
          request <- aux_request(m, input, sources, value, last)
          if (update) {
            request <- tryCatch(
              aux_previous_failure(m, alias, request, reviewed, last),
              error = identity
            )
          }
          if (inherits(request, "error")) {
            reason <- "publication_failed"
            msg <- conditionMessage(request)
          } else {
            requests[[m]] <- request
          }
        }
      }
    }
    if (!is.null(reason)) {
      waiting <- rbind(waiting, list(m, "blocked", reason, msg, NA_character_))
    }
  }
  plan <- if (length(requests)) {
    stamp::st_plan_rebuild(
      aux_table_path(names(requests)), include_targets = TRUE,
      requests = unname(requests)
    )
  }
  list(plan = plan, waiting = waiting, files = files, values = values)
}

aux_make <- function(measures, update_args = list(action = "update"),
                     reviewed = character(), inputs = .AUX_INPUTS) {
  if ("ppp" %in% measures) measures <- union(measures, "ppp_vintage")
  update_args$verbose <- update_args$verbose %||% FALSE
  run <- aux_plan(measures, inputs, update_args, reviewed)
  if (is.null(run$plan)) return(run$waiting)

  published <- new.env(parent = emptyenv())
  result <- stamp::st_rebuild(
    run$plan, aux_builder(update_args, run$files, run$values, published)
  )
  out <- data.table(
    measure = aux_table_name(result$path),
    result[c("status", "reason", "msg", "version_id")]
  )
  alias <- get_from_auxenv("aux_alias")
  done  <- out[status %in% c("built", "unchanged"), measure]
  for (m in intersect(done, names(published))) {
    tryCatch({
      if (out[measure == m, status] == "built" || aux_first_record(m, alias)) {
        do.call(save_aux_to_gh, published[[m]])
      }
    }, error = function(e) {
      out[measure == m, msg := paste("Saved, but its copy did not reach",
                                     "GitHub:", conditionMessage(e))]
    })
  }
  return(rbind(out, run$waiting))
}
