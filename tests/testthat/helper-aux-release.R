# Keep the real planner and version store. All outside inputs, branch changes
# and uploads are local to the test.
local_aux_release <- function(env = parent.frame()) {
  main <- as.character(fs::path_real(withr::local_tempdir(.local_envir = env)))
  store <- file.path(main, "aux_data")
  testthat::local_mocked_bindings(
    .stamp_aliases = new.env(parent = emptyenv()),
    .package = "stamp", .env = env
  )
  # As pipfun does in a new pipeline folder: the main folder is a store too,
  # and the tables must still go into the list of "aux".
  stamp::st_init(main, verbose = FALSE)
  stamp::st_init(store, alias = "aux", verbose = FALSE)
  withr::local_options(pipfun.main_dir = main, .local_envir = env)
  fake <- new.env(parent = emptyenv())
  fake$store <- store
  fake$branch <- "20990101_TEST"
  fake$input <- list(
    country_list = data.table(
      country_code = c("AAA", "BBB"), country_name = c("A", "B"),
      region_code = c("SSA", "EAP"), region = c("South", "East")
    ),
    pfw = make_valid_pfw_raw_fixture(),
    ppp = make_valid_ppp_raw_fixture(),
    cpi = make_valid_cpi_raw_fixture(),
    indicators = data.table(page = 1L, indicator_name = "example"),
    cp = data.table(year = 2000),
    gdm = make_gdm_raw()
  )
  fake$events <- character()
  fake$reads <- list()
  event <- function(action, repo) {
    fake$events <- c(fake$events, paste(action, repo))
  }
  file_id <- function(repo) {
    if (repo == "Class") repo <- "aux_country_list"
    stamp::st_hash_obj(fake$input[[sub("^aux_", "", repo)]])
  }
  testthat::local_mocked_bindings(
    .piplogenv = new.env(parent = emptyenv()),
    get_wrk_release = function(...) list(release = "20990101", identity = "TEST"),
    get_pip_folders = function(folder = NULL, ...) {
      if (isTRUE(fake$no_folder)) stop("no folder")
      if (is.null(folder)) list(aux_data = store, aux_metadata = store) else store
    },
    get_pip_aliases = function(...) "aux",
    get_repo_branches = function(repo, ...) {
      event("check", repo)
      list(release_branches = if (!repo %in% fake$missing) fake$branch)
    },
    compare_branch_content = function(repo, ...) {
      list(same_content = !repo %in% fake$outdated)
    },
    sync_release_branch = function(owner, repo, ref_branch, target_branch, ...) {
      stopifnot(identical(ref_branch, "DEV"), identical(target_branch, fake$branch))
      event("sync", repo)
      if (repo %in% fake$refused) stop("refused")
    },
    load_from_gh = function(measure, owner, branch, repo = paste0("aux_", measure),
                            tag = branch, filename = measure, ext = NULL, ...) {
      event("read", repo)
      file <- if (is.null(ext)) filename else paste0(filename, ".", ext)
      id <- if (repo %in% fake$old) "old" else file_id(repo)
      gh <- list(owner = owner, repo = repo, branch = branch, file_path = file,
                 gh_raw_sha = id)
      fake$reads[[measure]] <- c(gh, list(tag = tag))
      x <- copy(fake$input[[measure]])
      setattr(x, "gh", gh)
      x
    },
    confirm_branch_exists = function(...) TRUE,
    save_to_gh = function(df, repo, ...) {
      event("copy", repo)
      fake$copy <- copy(df)
      fake$saved <- file.exists(file.path(store, "gdp.qs2"))
      if (repo %in% fake$refused) stop("refused")
    },
    .package = "pipfun", .env = env
  )
  testthat::local_mocked_bindings(
    gh = function(endpoint, owner, repo, branch, ...) {
      event("tree", repo)
      if (repo %in% fake$offline) stop("offline")
      fake$tree <- c(owner, repo, branch)
      paths <- c("OutputData/CLASS.dta", "pfw.dta", "ppp.csv", "cpi.csv",
                 "indicators.csv", "gdm.csv", "sna.csv", "sna_metadata.csv",
                 "nan.csv", .AUX_INPUTS$cp$files[[1]]$file)
      list(tree = lapply(paths, function(x) list(path = x, sha = file_id(repo))))
    },
    .package = "gh", .env = env
  )
  testthat::local_mocked_bindings(
    .pipaux = new.env(parent = emptyenv()),
    .piplogenv = new.env(parent = emptyenv()),
    aux_country_list = function(action, ...) {
      x <- load_source(measure = "country_list", owner = "GPID-WB",
                       repo = "Class", branch = "master",
                       filename = "OutputData/CLASS", ext = "dta")
      pip_aux_save(x, "country_list", pk = "country_code")
    },
    .package = "pipaux", .env = env
  )
  return(fake)
}

aux_files_now <- function(root) {
  paths <- list.files(root, recursive = TRUE, full.names = TRUE,
                      all.files = TRUE, include.dirs = TRUE)
  list(paths, file.info(paths)[, c("size", "mtime")])
}
