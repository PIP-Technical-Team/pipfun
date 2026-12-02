test_that("registering releases updates metadata and makes them available to setup", {
  old_env <- as.list(.pipenv)
  withr::defer({
    rm(list = ls(envir = .pipenv), envir = .pipenv)
    list2env(old_env, envir = .pipenv)
  })
  root <- withr::local_tempdir()
  withr::local_envvar(PIP_ROOT_DIR = "")
  withr::local_options(pipfun.main_dir = NULL)
  releases <- data.table::data.table(release = "20251201", identity = "TEST")
  metadata <- list(owner = "test-owner", repo = "pip_info", branch = "releases")
  attr(releases, "metadata") <- metadata
  release_info <- list(sha = "test-sha", data_change = TRUE)
  testthat::local_mocked_bindings(
    get_pip_releases = function(...) data.table::copy(releases),
    save_to_gh = function(df, owner, repo, branch, metadata) {
      expect_identical(owner, "test-owner")
      expect_identical(repo, "pip_info")
      expect_identical(branch, "releases")
      expect_identical(metadata, attr(releases, "metadata"))
      saved <- data.table::copy(df)
      attr(saved, "metadata") <- metadata
      releases <<- saved
      release_info
    },
    get_latest_ppp_versions = function(...) stop("Unexpected PPP lookup"),
    init_pip_aliases = function(...) c(aux_data = "aux", pip_data = "pip")
  )
  testthat::local_mocked_bindings(
    st_init = function(root, ...) fs::dir_create(fs::path(root, ".stamp")),
    .package = "stamp"
  )

  for (attempt in seq_len(2L)) {
    result <- withVisible(new_pip_release(release = "20260101", identity = "TEST"))
    expect_false(result$visible)
    expect_identical(names(result$value), c("aux_dir", "pc_dir", "release_info"))
    expect_null(result$value$aux_dir)
    expect_null(result$value$pc_dir)
    expect_identical(result$value$release_info, release_info)
    expect_equal(releases$release, c("20251201", "20260101"))
    expect_equal(releases$identity, c("TEST", "TEST"))
    expect_length(fs::dir_ls(root, all = TRUE), 0L)
  }

  main_dir <- fs::path(root, getOption("pipfun.working_dir"))
  wr <- setup_working_release(release = "20260101", identity = "TEST",
                              main_dir = main_dir, root_dir = root, verbose = FALSE)
  expect_identical(wr$release, "20260101")
  expect_identical(wr$identity, "TEST")
  expect_identical(getOption("pipfun.main_dir"), main_dir)
  expect_identical(get_from_pipenv("stamp_root"), main_dir)
  expect_true(fs::dir_exists(get_from_pipenv("folder_paths")$aux_data))
  expect_false(any(fs::dir_exists(fs::path(main_dir, c("aux_data", "pc_data")))))
})

test_that("removing releases changes only matching metadata and preserves local directories", {
  root <- withr::local_tempdir()
  withr::local_envvar(PIP_ROOT_DIR = root)
  fs::dir_create(fs::path(root,
                          c("PIP_ingestion_pipeline_v2/aux_data/20260101_TEST",
                            "PIP_ingestion_pipeline_v2/pc_data/20260101_2021_01_02_TEST")))
  before <- fs::dir_ls(root, recurse = TRUE, all = TRUE)
  releases <- data.table::data.table(release = c("20260101", "20260101", "20251201"),
                                     identity = c("TEST", "PROD", "TEST"))
  metadata <- list(owner = "test-owner", repo = "pip_info", branch = "releases")
  attr(releases, "metadata") <- metadata
  saved <- NULL
  release_info <- list(sha = "test-sha", data_change = TRUE)
  testthat::local_mocked_bindings(
    get_pip_releases = function(...) data.table::copy(releases),
    save_to_gh = function(df, owner, repo, branch, metadata) {
      expect_identical(owner, "test-owner")
      expect_identical(repo, "pip_info")
      expect_identical(branch, "releases")
      expect_identical(metadata, attr(releases, "metadata"))
      saved <<- data.table::copy(df)
      release_info
    },
    get_latest_ppp_versions = function(...) stop("Unexpected PPP lookup")
  )

  result <- withVisible(remove_pip_release(release = "20260101", identity = "TEST",
                                           confirm_remove = TRUE))
  expect_false(result$visible)
  expect_identical(result$value, list(aux_dir = NULL, pc_dir = NULL,
                                     release_info = release_info))
  expect_identical(result$value$release_info, release_info)
  expect_equal(saved$release, c("20260101", "20251201"))
  expect_equal(saved$identity, c("PROD", "TEST"))
  expect_equal(fs::dir_ls(root, recurse = TRUE, all = TRUE), before)
})

test_that("declining confirmation never updates release metadata", {
  releases <- data.table::data.table(release = "20260101", identity = "TEST")
  testthat::local_mocked_bindings(
    get_pip_releases = function(...) data.table::copy(releases),
    save_to_gh = function(...) stop("Unconfirmed release must not be saved"),
    menu = function(...) 1L
  )

  suppressMessages(result <- withVisible(remove_pip_release(release = "20260101",
                                                           identity = "TEST",
                                                           confirm_remove = FALSE)))
  expect_false(result$visible)
  expect_false(result$value)
})

test_that("all PROD removals require the configured password before saving", {
  releases <- data.table::data.table(release = "20260101", identity = "PROD")
  attr(releases, "metadata") <- list(owner = "test-owner", repo = "pip_info",
                                    branch = "releases")
  testthat::local_mocked_bindings(
    get_pip_releases = function(...) data.table::copy(releases),
    pip_off_v2_pass = new_secret("test-only-password"),
    read_release_password = function() "wrong-test-password",
    save_to_gh = function(...) stop("Incorrect password must not permit saving")
  )

  expect_error(remove_pip_release(release = "20260101", identity = "PROD",
                                  confirm_remove = TRUE), "Password incorrect")
  testthat::with_mocked_bindings(
    expect_error(remove_pip_release(release = "20260101", identity = "PROD",
                                    confirm_remove = TRUE), "not configured"),
    pip_off_v2_pass = new_secret(""),
    read_release_password = function() stop("An unconfigured password must not be prompted")
  )

  release_info <- list(sha = "test-sha", data_change = TRUE)
  result <- testthat::with_mocked_bindings(
    withVisible(remove_pip_release(release = "20260101", identity = "PROD",
                                   confirm_remove = TRUE)),
    read_release_password = function() "test-only-password",
    save_to_gh = function(df, ...) {
      expect_equal(nrow(df), 0L)
      release_info
    }
  )
  expect_false(result$visible)
  expect_identical(result$value, list(aux_dir = NULL, pc_dir = NULL,
                                     release_info = release_info))
  expect_identical(result$value$release_info, release_info)
})

test_that("legacy directory and PPP arguments warn without touching the filesystem", {
  root <- withr::local_tempdir()
  withr::local_options(lifecycle_verbosity = "warning")
  releases <- data.table::data.table(release = "20260101", identity = "TEST")
  attr(releases, "metadata") <- list(owner = "test-owner", repo = "pip_info",
                                    branch = "releases")
  testthat::local_mocked_bindings(
    get_pip_releases = function(...) data.table::copy(releases),
    save_to_gh = function(...) list(sha = "test-sha"),
    get_latest_ppp_versions = function(...) stop("Unexpected PPP lookup")
  )

  for (argument in c("root_dir", "working_dir", "ppps")) {
    legacy_value <- if (argument == "ppps") 2021 else fs::path(root, "missing")
    args <- c(list(release = "20260101", identity = "TEST"),
               stats::setNames(list(legacy_value), argument))
    expect_warning(do.call(new_pip_release, args),
                     class = "lifecycle_warning_deprecated")
  }
  for (argument in c("working_dir", "ppps")) {
    legacy_value <- if (argument == "ppps") 2021 else fs::path(root, "missing")
    args <- c(list(release = "20260101", identity = "TEST", confirm_remove = TRUE),
               stats::setNames(list(legacy_value), argument))
    expect_warning(do.call(remove_pip_release, args),
                     class = "lifecycle_warning_deprecated")
  }
  expect_length(fs::dir_ls(root, all = TRUE), 0L)
})