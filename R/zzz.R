gls <- pipfun::pip_create_globals()

pipuax_default_options <- list(
  pipaux.cpivar        = "cpi2017",
  pipaux.pppvar        = "icp2017",
  pipaux.pppyear       = 2017,
  pipaux.popsrc        = "emi",
  pipaux.madsrc        = "https://www.rug.nl/ggdc/historicaldevelopment/maddison/data/mpd2020.dta",
  pipfun.ghowner       = "PIP-Technical-Team",
  joyn.verbose         = FALSE,
  joyn.reportvar       = ".joyn",
  pipaux.detail.raw    = FALSE,
  pipaux.detail.output = FALSE,
  pipfun.verbose       = FALSE,
  pipload.verbose      = FALSE,
  pipaux.working_dir   = "Y:/PIP_ingestion_pipeline_v2"
)

.onLoad <- function(libname, pkgname) {

  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Options --------

  op    <- options()
  toset <- !(names(pipuax_default_options) %in% names(op))

  if (any(toset)) options(pipuax_default_options[toset])

  tryCatch(aux_use_release(), error = function(e) NULL)

  # Initialize a log
  pipfun::log_init("pipaux_update_log", overwrite = TRUE)

  invisible()
}

# The release that pipfun works in now. Read again at each update: a session
# can change release after pipaux was loaded.
aux_use_release <- function() {
  # Keep the previous settings intact until all of the new ones are known.
  release <- pipfun::get_wrk_release(verbose = FALSE)
  folders <- pipfun::get_pip_folders(verbose = FALSE)
  alias <- pipfun::get_pip_aliases("aux_data", verbose = FALSE)
  meta <- pipfun::get_pip_aliases("aux_metadata", verbose = FALSE)
  fields <- list(release$release, release$identity, folders$aux_data,
                 folders$aux_metadata, alias, meta)
  present <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  if (!all(vapply(fields, present, logical(1))) ||
      !all(dir.exists(c(folders$aux_data, folders$aux_metadata)))) {
    cli::cli_abort("The working release, folders or aliases are missing.")
  }
  # A short name left over from another release could send the log or a
  # parent read to the wrong folder.
  for (key in c("aux_data", "aux_metadata")) {
    name <- if (key == "aux_data") alias else meta
    root <- stamp::st_alias_get(name)$root
    if (is.null(root) || fs::path_real(root) != fs::path_real(folders[[key]])) {
      cli::cli_abort("Alias {.val {name}} does not point to the release folder.")
    }
  }
  rlang::env_bind(
    .pipaux, wrk_release = release, pip_folders = folders,
    aux_data_path = folders$aux_data, aux_metadata_path = folders$aux_metadata,
    aux_alias = alias, aux_meta_alias = meta
  )
  invisible()
}
