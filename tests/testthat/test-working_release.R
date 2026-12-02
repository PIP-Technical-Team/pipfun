library(testthat)
library(withr)

test_that("main_dir is initialized at load time without overwriting overrides", {
  root <- withr::local_tempdir()
  withr::local_envvar(PIP_ROOT_DIR = root)
  withr::local_options(pipfun.main_dir = NULL, pipfun.log.auto = FALSE)

  getFromNamespace(".onLoad", "pipfun")(NULL, NULL)
  expect_equal(getOption("pipfun.main_dir"),
                 fs::path(root, getOption("pipfun.working_dir")))

  override <- fs::path(root, "custom")
  options(pipfun.main_dir = override)
  getFromNamespace(".onLoad", "pipfun")(NULL, NULL)
  expect_identical(getOption("pipfun.main_dir"), override)
})

test_that("setup repairs stale main_dir and creates only current repositories", {
  old_env <- as.list(.pipenv)
  withr::defer({
    rm(list = ls(envir = .pipenv), envir = .pipenv)
    list2env(old_env, envir = .pipenv)
  })
  root <- withr::local_tempdir()
  withr::local_envvar(PIP_ROOT_DIR = root)
  withr::local_options(pipfun.main_dir = fs::path("", getOption("pipfun.working_dir")))
  releases <- data.table::data.table(release = "20260101", identity = "TEST")
  aliases <- c(aux_data = "aux", pip_data = "pip")
  testthat::local_mocked_bindings(
    get_latest_pip_release = function(...) data.table::copy(releases),
    get_pip_releases = function(...) data.table::copy(releases),
    load_from_gh = function(...) stop("Setup must not look up a legacy vintage"),
    init_pip_aliases = function(...) aliases
  )
  testthat::local_mocked_bindings(
    st_init = function(root, ...) fs::dir_create(fs::path(root, ".stamp")),
    .package = "stamp"
  )
  main_dir <- fs::path(root, getOption("pipfun.working_dir"))

  for (release in list(NULL, "20260101")) {
    result <- withVisible(setup_working_release(release = release,
                                                identity = "TEST",
                                                verbose = FALSE))

    expect_false(result$visible)
    expect_equal(result$value, list(release = "20260101", identity = "TEST",
                                    ppp = getOption("pipfun.ppps")[1]))
    expect_equal(getOption("pipfun.main_dir"), main_dir)
    expect_equal(get_from_pipenv("stamp_root"), main_dir)
    folders <- get_from_pipenv("folder_paths")
    expect_true(all(fs::dir_exists(unlist(folders, use.names = FALSE))))
    expect_true(fs::dir_exists(fs::path(main_dir, ".stamp")))
    expect_equal(folders$aux_data,
                   fs::path(main_dir, "aux_repository", "aux_data", "20260101_TEST"))
    expect_false(any(fs::dir_exists(fs::path(main_dir, c("pc_data", "aux_data")))))
    expect_false(fs::dir_exists(fs::path(root, "pip_ingestion_pipeline")))
    expect_null(get_from_pipenv("gls")$vintage_dir)
    expect_null(get_from_pipenv("gls")$OUT_DIR_PC)
    expect_equal(get_from_pipenv("gls")$PIP_DATA_DIR, fs::path(root, "PIP-Data_QA"))
    expect_identical(get_from_pipenv("pip_aliases"), aliases)
  }
})

test_that("missing root configuration fails before any GitHub call", {
  withr::local_envvar(PIP_ROOT_DIR = NA)
  withr::local_options(pipfun.main_dir = NULL)
  testthat::local_mocked_bindings(
    get_latest_pip_release = function(...) stop("Unexpected GitHub read"),
    get_pip_releases = function(...) stop("Unexpected GitHub read")
  )

  for (main_dir in list(NULL, "", fs::path("", getOption("pipfun.working_dir")))) {
    expect_error(setup_working_release(main_dir = main_dir, verbose = FALSE),
                   "PIP_ROOT_DIR")
    expect_error(set_pip_folders(main_dir = main_dir, verbose = FALSE),
                   "PIP_ROOT_DIR")
  }
  expect_error(resolve_main_dir(NA_character_), "main_dir")
  expect_error(resolve_main_dir(c("one", "two")), "main_dir")
})

test_that("explicit main_dir works without conflating it with the globals root", {
  old_env <- as.list(.pipenv)
  withr::defer({
    rm(list = ls(envir = .pipenv), envir = .pipenv)
    list2env(old_env, envir = .pipenv)
  })
  withr::local_envvar(PIP_ROOT_DIR = NA)
  withr::local_options(pipfun.main_dir = NULL)
  root <- withr::local_tempdir()
  main_dir <- fs::path(root, "custom")
  releases <- data.table::data.table(release = "20260101", identity = "TEST")
  testthat::local_mocked_bindings(
    get_latest_pip_release = function(...) data.table::copy(releases),
    init_pip_aliases = function(...) c(aux_data = "aux")
  )
  testthat::local_mocked_bindings(
    st_init = function(root, ...) fs::dir_create(fs::path(root, ".stamp")),
    .package = "stamp"
  )

  expect_silent(setup_working_release(main_dir = main_dir, root_dir = root,
                                     identity = "TEST", verbose = FALSE))
  expect_equal(getOption("pipfun.main_dir"), main_dir)
  expect_equal(get_from_pipenv("gls")$PIP_DATA_DIR, fs::path(root, "PIP-Data_QA"))
  expect_false(any(fs::dir_exists(fs::path(main_dir, c("pc_data", "aux_data")))))
})

# ------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------
create_temp_main_dir <- function() {
  tmp <- tempfile("piptest_")
  dir.create(tmp, recursive = TRUE)
  tmp
}

clear_pipenv <- function() {
  env <- get_pipenv()
  rm(list = ls(envir = env), envir = env)
}

restore_pipenv <- function() {
  # Re-run setup_working_release for the shared_main_dir
  setup_working_release(
    release = lr_shared$release,
    identity = lr_shared$identity,
    verbose  = FALSE,
    main_dir = shared_main_dir,
    alias_include_release = TRUE
  )
}

# ------------------------------------------------------------------
# Single shared working release for the whole test file
# (prevents re-registering the same short aliases for different folders
#  across multiple temp dirs in the same R session)
# ------------------------------------------------------------------
shared_main_dir <- create_temp_main_dir()
lr_shared <- data.table::data.table(release = "20260101", identity = "TEST")
withr::local_options(pipfun.main_dir = getOption("pipfun.main_dir"))

# --- run setup once for the file (replace local_test_setup) ---
clear_pipenv()
tryCatch(
  {
    testthat::with_mocked_bindings(
      setup_working_release(
        release  = lr_shared$release,
        identity = lr_shared$identity,
        verbose  = FALSE,
        main_dir = shared_main_dir,
        alias_include_release = TRUE
      ),
      get_pip_releases = function(...) data.table::copy(lr_shared),
      init_pip_aliases = function(...) c(aux_data = "aux", pip_data = "pip")
    )
  },
  error = function(e) {
    if (grepl("already registered for a different folder", conditionMessage(e))) {
      testthat::skip("Existing global stamp aliases detected; skipping working_release tests")
    }
    stop(e)
  }
)

# ------------------------------------------------------------------
# set_pip_folders (pure function; safe to test)
# ------------------------------------------------------------------
test_that("set_pip_folders returns expected structure and creates directories", {
  folders <- set_pip_folders(
    main_dir = shared_main_dir,
    release  = lr_shared$release,
    identity = lr_shared$identity
  )

  expect_s3_class(folders, "pip_folder_paths")

  expect_true(all(c(
    "stamp_root",
    "aux_data", "aux_metadata",
    "dlw_data", "dlw_inventory", "dlw_metadata",
    "pip_data", "pip_metadata",
    "pip_inventory", "pip_master_inventory"
  ) %in% names(folders)))

  expect_true(dir.exists(folders$aux_data))
  expect_true(dir.exists(folders$pip_data))
  expect_true(dir.exists(folders$pip_inventory))
})

# ------------------------------------------------------------------
# setup_working_release (state validation only)
# ------------------------------------------------------------------
test_that("setup_working_release populated .pipenv with expected entries", {
  expect_true(exists("wrk_release",  envir = .pipenv, inherits = FALSE))
  expect_true(exists("gls",          envir = .pipenv, inherits = FALSE))
  expect_true(exists("folder_paths", envir = .pipenv, inherits = FALSE))
  expect_true(exists("pip_aliases",  envir = .pipenv, inherits = FALSE))

  folders <- get_from_pipenv("folder_paths")
  aliases <- get_from_pipenv("pip_aliases")

  expect_s3_class(folders, "pip_folder_paths")
  expect_type(aliases, "character")
  expect_true(length(aliases) > 0)
  # alias names correspond to folder keys
  expect_true(all(names(aliases) %in% names(folders)))
})

# ------------------------------------------------------------------
# get_wrk_release
# ------------------------------------------------------------------


test_that("get_wrk_release errors if working release not set", {

  old_env <- as.list(.pipenv)
  clear_pipenv()

  withr::defer({
    list2env(old_env, envir = .pipenv)
  })

  expect_error(
    get_wrk_release(verbose = FALSE),
    "Working release has not been set up"
  )
})

# ------------------------------------------------------------------
# get_pip_folders
# ------------------------------------------------------------------
test_that("get_pip_folders errors if folder_paths not set", {

  old_env <- as.list(.pipenv)
  clear_pipenv()

  withr::defer({
    list2env(old_env, envir = .pipenv)
  })

  expect_error(
    get_pip_folders(verbose = FALSE),
    "PIP folder paths have not been set up"
  )
})

# ------------------------------------------------------------------
# get_pip_aliases
# ------------------------------------------------------------------

test_that("get_pip_aliases errors if pip_aliases not set", {

  old_env <- as.list(.pipenv)
  clear_pipenv()

  withr::defer({
    list2env(old_env, envir = .pipenv)
  })

  expect_error(
    get_pip_aliases(verbose = FALSE),
    "PIP aliases have not been set up"
  )
})