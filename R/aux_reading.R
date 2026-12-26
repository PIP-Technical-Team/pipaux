# Every aux_ function reads through these two. During an update they give
# exactly the versions that stamp planned with, and stop when a function reads
# something that .AUX_INPUTS does not name. So a missing entry in that list is
# an error, never an old table that nobody hears about.

source_key <- \(owner, repo, branch, file) {
  sprintf("%s/%s@%s:%s", owner, repo, branch, file)
}

# Name read failures at the point of the read, before another function can
# wrap the error or replace its call.
aux_read_error <- function(e) {
  rlang::abort(conditionMessage(e), class = "stamp_external_failure")
}

load_source <- function(...) {
  run <- .pipaux$collect
  if (is.null(run)) return(pipfun::load_from_gh(...))

  args <- list(...)
  file <- args$filename %||% args$measure
  if (!is.null(args$ext) && !nzchar(fs::path_ext(file))) {
    file <- paste0(file, ".", args$ext)
  }
  key <- source_key(
    args$owner %||% getOption("pipfun.ghowner"),
    args$repo %||% paste0("aux_", args$measure), args$branch, file
  )
  i <- match(key, run$files$read_key)
  if (is.na(i)) {
    rlang::abort(paste0("aux_", run$id, "() reads ", key,
                        ", which .AUX_INPUTS does not name."))
  }

  # pipfun downloads from tag and records branch. Both name the planned ref.
  args$owner <- run$files$owner[i]
  args$repo <- run$files$repo[i]
  args$branch <- run$files$branch[i]
  args$tag <- args$branch
  x <- tryCatch(do.call(pipfun::load_from_gh, args), error = aux_read_error)
  gh <- attr(x, "gh", exact = TRUE)
  read <- source_key(gh$owner, gh$repo, gh$branch, gh$file_path)
  if (!identical(read, run$files$key[i]) ||
      !identical(gh$gh_raw_sha, run$files$sha[i])) {
    rlang::abort(paste("GitHub gave another copy of", key, "than the one",
                       "planned. It can take five minutes. Run it again."),
                 class = "stamp_external_failure")
  }
  return(x)
}

load_table <- function(measure, verbose = FALSE, ...) {
  run <- .pipaux$collect
  if (is.null(run)) {
    return(pipload::load_aux_data(measure = measure, verbose = verbose, ...))
  }
  version <- run$parents[measure]
  if (is.na(version)) {
    rlang::abort(paste0("aux_", run$id, "() reads the table ", measure,
                        ", which .AUX_INPUTS does not name."),
                 class = "stamp_deterministic_failure")
  }
  tryCatch(
    pipload::pip_read(aux_table_path(measure), version = unname(version),
                      alias = get_from_auxenv("aux_alias"), verbose = FALSE),
    error = aux_read_error
  )
}
