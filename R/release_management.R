#' Create new release for PIP update
#'
#' Register or remove release metadata in GitHub without creating or deleting
#' local data directories. Use [setup_working_release()] to initialize the
#' repository folders for a registered release.
#'
#' @inheritParams create_new_branch
#' @inheritDotParams get_pip_releases
#' @param root_dir Deprecated and ignored here. Supply `main_dir` and `root_dir`
#'   to [setup_working_release()] to choose local repository and globals paths.
#' @param release character: release name in the form of "%Y%m%d". Defaults to current date.
#' @param identity character. Defaults to the first value of `getOption("pipfun.identities")`
#' @param confirm_remove logical: if `TRUE`, skip the YES/NO confirmation for
#'   removing release metadata. PROD removals still require the configured
#'   password. Defaults to `getOption("pipfun.confirm_remove")`.
#' @param working_dir Deprecated and ignored here. Use `main_dir` in
#'   [setup_working_release()] to choose local repository paths.
#' @param ppps Deprecated. Registering a release no longer depends on PPP versions.
#'
#' @return Invisibly returns a list with `aux_dir`, `pc_dir`, and `release_info`.
#'   `release_info` contains the metadata returned by [save_to_gh()]. The retained
#'   compatibility fields `aux_dir` and `pc_dir` are `NULL` because local
#'   directories are no longer managed here.
#'   If confirmation is declined, `remove_pip_release()` invisibly returns
#'   `FALSE`.
#' @export
#'
#' @examples
#' \dontrun{
#' new_pip_release()
#' }
new_pip_release <-
  function(release     = format(Sys.Date(), "%Y%m%d"),
           identity    = getOption("pipfun.identities"),
           verbose     = getOption("pipfun.verbose"),
           root_dir    = lifecycle::deprecated(),
           working_dir = lifecycle::deprecated(),
           ppps        = lifecycle::deprecated(),
           ...) {

  identity  <- match.arg(identity)
  check_pip_release_inputs(list(release = release))

  if (!missing(root_dir)) {
    lifecycle::deprecate_warn("1.0.2", "new_pip_release(root_dir)",
                              details = "Use setup_working_release() to initialize repository folders.")
  }
  if (!missing(working_dir)) {
    lifecycle::deprecate_warn("1.0.2", "new_pip_release(working_dir)",
                              details = "Use setup_working_release() to initialize repository folders.")
  }
  if (!missing(ppps)) {
    lifecycle::deprecate_warn("1.0.2", "new_pip_release(ppps)",
                              details = "Registering a release no longer depends on PPP versions.")
  }


  # add new release to pool --------
  ## get current releases ---------
  pr <- get_pip_releases(...)
  # pr <- get_pip_releases(force = TRUE)
  mt <- attr(pr, "metadata") # get metadata from GH


  # Create new release ----
  nt <- data.table(release  = release,
                   identity = identity)

  dt <- rbindlist(list(pr, nt),
                  fill = TRUE,
                  use.names = TRUE) |>
    unique()

  # Update release info ----------

  release_info <-
    save_to_gh(df       = dt,
             owner    = mt$owner,
             repo     = mt$repo,
             branch   = mt$branch,
             metadata = mt)

  return(invisible(list(
    aux_dir = NULL,
    pc_dir = NULL,
    release_info = release_info
  )))

}


#' Create directories in folder
#'
#' This function is an informative wrapper around [fs::dir_create]
#'
#' @param wdir chracter: working directory path
#' @param dirs chracter: directories to be created inside or removed from
#'   `wdir`
#' @param verbose logical: print directory messages when `TRUE`.
#'   Defaults to `getOption("pipfun.verbose")`.
#'
#' @return logical vector. the names of the elements correspond to the directory
#'   paths
#' @export
create_dir <- function(wdir, dirs,
                       verbose = getOption("pipfun.verbose")) {
  dir_ex <- fs::path(wdir, dirs) |>
    fs::dir_exists()

  if (all(dir_ex == TRUE)) {
    if (verbose)
      cli::cli_alert_info("All versions already exist. No folder will be created")
    return(invisible(dir_ex))
  }

  dirs <- dir_ex[dir_ex == FALSE]
  dirs_ex <- names(dirs) |>
    fs::dir_create(recurse = TRUE) |>
    fs::dir_exists()

  return(dirs_ex)
}



#' Remove a PIP release from GitHub
#'
#' CAUTION: Use this functions with care.
#' @rdname new_pip_release
#'
#' @export
remove_pip_release <-
  function(release,
           identity       = getOption("pipfun.identities"),
           verbose        = getOption("pipfun.verbose"),
           working_dir    = lifecycle::deprecated(),
           ppps           = lifecycle::deprecated(),
           confirm_remove = getOption("pipfun.confirm_remove"),
           ...) {
  # defenses ----------
  identity  <- match.arg(identity)
  check_pip_release_inputs(list(release = release))

  if (!missing(working_dir)) {
    lifecycle::deprecate_warn("1.0.2", "remove_pip_release(working_dir)",
                              details = "Removing release metadata no longer deletes local directories.")
  }
  if (!missing(ppps)) {
    lifecycle::deprecate_warn("1.0.2", "remove_pip_release(ppps)",
                              details = "Removing a release no longer depends on PPP versions.")
  }

  # add new release to pool --------
  ## get current releases ---------
  pr <- get_pip_releases(...)
  # pr <- get_pip_releases(force = TRUE)
  mt <- attr(pr, "metadata") # get metadata from GH


  # find release to be removed ----
  filtered_pr  <-
    find_release(pr      = pr,
                 release = release,
                 identity = identity)

  # update release data
  dt <-  pr[!filtered_pr, on = c("release", "identity")]

  if (confirm_remove == FALSE) {
    cli::cli_alert_danger("Are you sure you want to remove release
                          {.field {release}} ({.field {identity}}) from GitHub?")
    selection <- menu(choices = c("NO", "YES"),
                      title = "")
    if (selection != 2) {
      cli::cli_alert_danger("release was not removed")
      return(invisible(FALSE))
    }
  }

  if (identity == "PROD") {
    if (!is.character(pip_off_v2_pass) || length(pip_off_v2_pass) != 1L ||
        is.na(pip_off_v2_pass) || !nzchar(pip_off_v2_pass)) {
      cli::cli_abort("The PROD release removal password is not configured.")
    }
    pass <- read_release_password()
    if (pass != pip_off_v2_pass) {
      cli::cli_abort("Password incorrect")
    }
  }


  # Update release info ----------


  release_info <-
    save_to_gh(df       = dt,
               owner    = mt$owner,
               repo     = mt$repo,
               branch   = mt$branch,
               metadata = mt)

  return(invisible(list(
    aux_dir = NULL,
    pc_dir = NULL,
    release_info = release_info
  )))

}

read_release_password <- function() {
  readline("Enter password to remove PROD release: ")
}


#' @rdname create_dir
#' @export
remove_dir <- function(wdir, dirs,
                       verbose = getOption("pipfun.verbose")) {
  dir_ex <- fs::path(wdir, dirs) |>
    fs::dir_exists()
  dir_no_ex <- dir_ex == FALSE

  if (any(dir_no_ex)) {
    if (verbose) {
      dir_names <- names(dir_no_ex)
      cli::cli_alert_info("Folder{?s} {.file {dir_names}} {?does/do} not exist")
    }
    return(invisible(dir_names))
  }


  deleted_dir <-
    names(dir_ex) |>
    fs::dir_delete() |>
    {\(.) !fs::dir_exists(.)}()

  return(deleted_dir)
}






new_aux_release <- function(measure     = NULL,
                            release = format(Sys.Date(), "%Y%m%d"),
                            ref_branch  = "DEV",
                            new_branch  = paste(release,
                                                identity[1],
                                                sep = "_"),
                            verbose     = getOption("pipfun.verbose")
                            ) {

}


#' Get PIP releases
#'
#' All the releases available in PIP in any of the servers. These are the
#' releases available in the `releases` branch of the `pip_info` repo. If you
#' need to load the `releases` available in the `.pipenv` environment, you may
#' use `get_from_pipenv("releases")`
#'
#' @inheritParams get_file_info_from_gh
#' @inheritParams download_and_read_file
#' @param verbose logical: whether to display additional information
#'
#' @return data.table with releases table
#' @export
#'
#' @examples
#' get_pip_releases()
get_pip_releases <- function(owner     = getOption("pipfun.ghowner"),
                             repo      = "pip_info",
                             file_path = "releases.csv",
                             branch    = "releases",
                             verbose   = getOption("pipfun.verbose"),
                             creds     = NULL) {


  # Check if releases available in .pipenv
  pr <- get_file_from_gh(owner = owner,
                         repo = repo,
                         branch =  branch,
                         file_path = file_path,
                         creds = creds)

  rlang::env_poke(.pipenv, "releases", pr)
  pr

}



#' Get latest PIP release
#'
#' latest PIP release per identity
#'
#' @param identity character: one of "PROD", "INT", or "TEST"
#' @inheritDotParams get_pip_releases
#'
#' @return data.table with most recent release
#' @export
#'
#' @examples
#' get_latest_pip_release()
get_latest_pip_release <- function(identity = getOption("pipfun.identities"),
                                   ...) {

  iden <- match.arg(identity)
  df   <- get_pip_releases(...)

  # Filter by identity and get max
  df <- df[identity == iden
           ][,
             .SD[which.max(release)]]
  # return
  df
}


#' check arguments of release functions
#'
#' @param call_args arguments from release function in form of list. they should
#'   be created using [all_args]
#'
#' @return invisible TRUE if everything goes well
#' @keywords internal
check_pip_release_inputs <- function(call_args) {
  list2env(call_args, envir = environment())

  if (exists("release", envir = environment(), inherits = FALSE)) {
    if (!grepl("[0-9]{8}", release))
      cli::cli_abort("{.arg release} must be a numeric chracter,
                     representing a date in the form {.field \"%Y%m%d\"}.
                     You provided {.strong {release}}")
  }

  invisible(TRUE)
}



# find release  ----
#' Find release in releases table
#'
#' @inheritParams get_latest_pip_release
#' @inheritParams new_pip_release
#' @param pr PIP Releases table from [get_pip_releases]
#'
#' @return invisible data frame with filtered release
#'
#' @keywords internal
find_release <- function(pr = NULL, release, identity) {
  release2del  <- release
  identity2del <- identity

  if (is.null(pr))
    pr <- get_pip_releases()

  filtered_pr  <- pr[release == release2del & identity == identity2del]
  nr <- nrow(filtered_pr)

  if (nr == 0) {
    cli::cli_abort("Release {.field {release2del}_{identity2del}} does not exist")
  } else if (nr > 1) {
    cli::cli_abort("Release {.field {release2del}_{identity2del}} does
                     uniquely identify the data.
                     Check with
                     {.run pipfun::get_pip_releases(force = TRUE)}")
  }
  invisible(filtered_pr)
}

# Implement branch release management -wrapper function
# TODO

