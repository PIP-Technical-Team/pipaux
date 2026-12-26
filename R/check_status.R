#' @title Check GitHub status for an auxiliary data measure
#'
#' @description
#' Checks if the release branch for a measure is present and up to date with DEV on GitHub.
#'
#' @param measure Character. Name of the auxiliary data measure (e.g., `"cpi"`).
#' @param repo Character. GitHub repository name.
#' @param owner Character. GitHub repository owner.
#' @param release_branch Character. Name of the release branch to check.
#' @param verbose Logical. If `TRUE`, prints status messages. Default is `TRUE`.
#'
#' @return A named list with:
#'   \describe{
#'     \item{update_gh}{Logical or `NA`. `TRUE` if an update is needed, `FALSE` if up to date, `NA` if status could not be determined.}
#'     \item{gh_reason}{Character. Human-readable explanation of the status.}
#'   }
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' check_github_status("cpi", "aux_cpi", "myuser", "20250101_TEST")
#' }
check_github_status <- function(measure,
                                repo,
                                owner,
                                release_branch,
                                verbose = TRUE) {
  
  # Skip GitHub check for the "countries" measure
  if (measure == "countries" || measure == "missing_data") {
    if (verbose) {
      cli::cli_alert_info("Skipping GitHub check for measure 'countries'.")
    }
    return(invisible(list(update_gh = FALSE, gh_reason = "Skipped")))
  }

  # Default: unknown
  update_gh <- NA
  reason    <- "Unknown GitHub status"

  gh_branches <- tryCatch(
    pipfun::get_repo_branches(owner = owner, repo = repo),
    error = function(e) {
      if (verbose) {
        cli::cli_alert_danger(
          "GitHub repository not found or unreachable: {e$message}"
        )
      }
      return(NULL)
    }
  )

  if (is.null(gh_branches)) {
    return(list(update_gh = NA, reason = "GitHub unreachable"))
  }

  if (!(release_branch %in% gh_branches$release_branches)) {
    if (verbose) {
      cli::cli_alert_warning(
        "GitHub branch {.strong {release_branch}} does not exist. Update required."
      )
    }
    return(list(update_gh = TRUE, reason = "Release branch missing"))
  }

  cmp <- tryCatch(
    pipfun::compare_branch_content(
      owner    = owner,
      repo     = repo,
      branch1  = "DEV",
      branch2  = release_branch,
      verbose  = FALSE
    ),
    error = function(e) {
      if (verbose) {
        cli::cli_alert_danger(
          "Failed to compare GitHub branches: {e$message}"
        )
      }
      return(NULL)
    }
  )

  if (is.null(cmp)) {
    return(list(update_gh = NA, reason = "Branch comparison failed"))
  }

  if (isTRUE(cmp$same_content)) {
    if (verbose) {
      cli::cli_alert_success(
        "GitHub branch {.strong {release_branch}} is up to date with DEV."
      )
    }
    update_gh <- FALSE
    reason    <- "GitHub up to date"
  } else {
    if (verbose) {
      cli::cli_alert_warning(
        "GitHub branch {.strong {release_branch}} is outdated. Update required."
      )
    }
    update_gh <- TRUE
    reason    <- "GitHub branch outdated"
  }

  list(update_gh = update_gh, reason = reason)
}
