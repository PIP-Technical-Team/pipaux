#' Update one auxiliary table and its inputs
#'
#' Calls [update_aux_measures()]. Naming PPP includes its list of vintages.
#'
#' @param measure Name of the table to update.
#' @param processed Obsolete. stamp now keeps track of the work.
#' @inheritParams update_aux_measures
#' @inherit update_aux_measures return
#' @export
#' @examples
#' \dontrun{
#' aux_fun("pfw")
#' }
aux_fun <- function(measure,
                    repo      = NULL,
                    owner     = getOption("pipfun.ghowner"),
                    processed = new.env(parent = emptyenv()),
                    tag       = NULL,
                    log       = TRUE,
                    log_overwrite = TRUE,
                    verbose   = FALSE,
                    halt_on_dep_fail = FALSE,
                    log_name  = NULL) {
  if (!missing(processed)) {
    cli::cli_warn("{.arg processed} is obsolete. stamp tracks the work.")
  }
  update_aux_measures(
    measures = measure, repo = repo, owner = owner, tag = tag, log = log,
    log_overwrite = log_overwrite, verbose = verbose,
    halt_on_dep_fail = halt_on_dep_fail, log_name = log_name
  )
}

aux_measures <- function(measures) {
  available <- names(.AUX_INPUTS)
  unknown <- setdiff(measures, available)
  if (length(unknown)) {
    cli::cli_abort("Unknown measure(s): {.val {unknown}}.")
  }
  return(unique(measures %||% available))
}

#' List auxiliary tables that are due or waiting
#'
#' Reads the current release and its sources without updating branches,
#' calculating tables, saving records or writing a log.
#'
#' @inheritParams update_aux_measures
#' @return A data.table of requested tables that are not current, with
#'   `measure`, `status` (`run` or `blocked`) and `reason`. A change to an
#'   input can put a table on this list even if its own files did not change.
#' @export
#' @examples
#' \dontrun{
#' aux_pending(c("pfw", "cpi"))
#' }
aux_pending <- function(measures = NULL) {
  requested <- aux_measures(measures)
  run <- aux_plan(requested, .AUX_INPUTS)
  pending <- run$waiting[, .(measure, status, reason)]
  if (!is.null(run$plan)) {
    plan <- run$plan
    pending <- rbind(pending, data.table(
      measure = unname(run$names[plan$path]),
      status = plan$decision, reason = plan$reason
    ))
  }
  return(pending[measure %in% requested & status != "skip"])
}

#' Update auxiliary tables and their inputs
#'
#' stamp checks the files, other tables, values and functions each table
#' uses. A failed input blocks its dependants. Other tables can still run.
#' A failed read or save is eligible on the next update. A data error needs
#' both a correction and review. Read the log with
#' `pipfun::log_get("pipaux_update_log")`.
#'
#' @param measures Table names or `NULL` for all tables.
#' @param repo Override the repository for the named tables' own files.
#'   Shared sources keep their declared repositories.
#' @param owner GitHub owner for sources without a fixed owner.
#' @param tag Read this branch or tag instead of the release branch.
#'   Only release branches are brought up to date from DEV.
#' @param log Record the outcome of each table.
#' @param log_overwrite Replace the log. Set to `FALSE` to append.
#' @param verbose Show progress.
#' @param halt_on_dep_fail Raise an error after the run if any table failed
#'   or is waiting.
#' @param log_save Save the log to the auxiliary metadata folder.
#' @param log_name Log name. Defaults to `"pipaux_update_log"`.
#' @param reviewed Names of tables whose failed checks an analyst reviewed.
#' @return Invisibly, a data.table with `measure`, `status` (built, unchanged,
#'   skipped, failed or blocked), `reason`, `msg` and `version_id`. Includes
#'   inputs. Naming `ppp` also updates `ppp_vintage`.
#' @export
#' @examples
#' \dontrun{
#' update_aux_measures()
#' update_aux_measures("pfw", reviewed = "pfw")
#' }
update_aux_measures <- function(
  measures = NULL,
  repo = NULL,
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  log = TRUE,
  log_overwrite = TRUE,
  verbose = FALSE,
  halt_on_dep_fail = FALSE,
  log_save = FALSE,
  log_name = NULL,
  reviewed = character()
) {
  measures <- aux_measures(measures)
  args <- list(action = "update", owner = owner, repo = repo,
               tag = tag, verbose = verbose)
  result <- aux_make(measures, args, reviewed)
  problems <- result$status %in% c("failed", "blocked")
  if (log) {
    log_name <- init_aux_log(log_overwrite, log_name)
    on.exit(finalize_aux_log(), add = TRUE)
    for (i in seq_len(nrow(result))) {
      row <- result[i]
      event <- if (problems[i]) "error" else if (row$status == "skipped") {
        "info"
      } else "update"
      pipfun::log_add(
        event = event, name = log_name, args = list(),
        message = paste(stats::na.omit(c(row$measure, row$status, row$reason, row$msg)),
                        collapse = " "),
        logmeta = list(step = "END", measure = row$measure,
                       status = row$status, reason = row$reason)
      )
    }
    .piplogenv[[log_name]] <- pipfun::log_get(log_name)
    if (log_save) {
      pipfun::log_save(name = log_name, alias = get_from_auxenv("aux_meta_alias"))
    }
  }
  if (halt_on_dep_fail && any(problems)) {
    cli::cli_abort("Failed or blocked tables: {.val {result$measure[problems]}}.")
  }
  return(invisible(result))
}
