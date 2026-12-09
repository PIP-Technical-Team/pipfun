# Package index

## Working releases and versions

- [`get_latest_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/get_latest_pip_release.md)
  : Get latest PIP release
- [`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md)
  : Get PIP releases
- [`get_ppp_versions()`](https://pip-technical-team.github.io/pipfun/reference/get_ppp_versions.md)
  [`get_latest_ppp_versions()`](https://pip-technical-team.github.io/pipfun/reference/get_ppp_versions.md)
  : get most recent version of PPP
- [`get_wrk_release()`](https://pip-technical-team.github.io/pipfun/reference/get_wrk_release.md)
  : Retrieve and assign the active working release
- [`log_versions()`](https://pip-technical-team.github.io/pipfun/reference/log_versions.md)
  : List available versions of a saved log
- [`new_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
  [`remove_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
  : Create new release for PIP update
- [`pip_create_vintage()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_vintage.md)
  : Create output directory name
- [`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
  : Set up a PIP working release in the local environment
- [`sync_release_branch()`](https://pip-technical-team.github.io/pipfun/reference/sync_release_branch.md)
  : Create or Update release branch of a GH repo

## Logging

- [`log_add()`](https://pip-technical-team.github.io/pipfun/reference/log_add.md)
  : Add a log entry
- [`log_exists()`](https://pip-technical-team.github.io/pipfun/reference/log_exists.md)
  : Check whether a log exists
- [`log_filter()`](https://pip-technical-team.github.io/pipfun/reference/log_filter.md)
  : Filter log entries
- [`log_get()`](https://pip-technical-team.github.io/pipfun/reference/log_get.md)
  : Get a log
- [`log_has_errors()`](https://pip-technical-team.github.io/pipfun/reference/log_has_errors.md)
  : Check whether a log contains any errors
- [`log_info()`](https://pip-technical-team.github.io/pipfun/reference/log_info.md)
  [`log_warn()`](https://pip-technical-team.github.io/pipfun/reference/log_info.md)
  [`log_error()`](https://pip-technical-team.github.io/pipfun/reference/log_info.md)
  : Log an error, warning, or info event
- [`log_init()`](https://pip-technical-team.github.io/pipfun/reference/log_init.md)
  : Initialize a new log
- [`log_load()`](https://pip-technical-team.github.io/pipfun/reference/log_load.md)
  : Load a log from disk
- [`log_names()`](https://pip-technical-team.github.io/pipfun/reference/log_names.md)
  : List all active logs
- [`log_reset()`](https://pip-technical-team.github.io/pipfun/reference/log_reset.md)
  : Reset or delete a log from memory
- [`log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.md)
  : Save a log to disk
- [`log_save_checkpoint()`](https://pip-technical-team.github.io/pipfun/reference/log_save_checkpoint.md)
  : Save a named logging checkpoint
- [`log_show()`](https://pip-technical-team.github.io/pipfun/reference/log_show.md)
  : Print a log nicely (for use in vignettes or reports)
- [`log_summary()`](https://pip-technical-team.github.io/pipfun/reference/log_summary.md)
  : Summarize log contents

## GitHub and branches

- [`compare_branch_content()`](https://pip-technical-team.github.io/pipfun/reference/compare_branch_content.md)
  : Compare content of two branches
- [`compare_branches_sha()`](https://pip-technical-team.github.io/pipfun/reference/compare_branches_sha.md)
  : Compare the SHA of the latest commit of two branches
- [`confirm_branch_exists()`](https://pip-technical-team.github.io/pipfun/reference/confirm_branch_exists.md)
  : confirm branch exists in repo
- [`create_new_branch()`](https://pip-technical-team.github.io/pipfun/reference/create_new_branch.md)
  : Create new branch in repo
- [`delete_branch()`](https://pip-technical-team.github.io/pipfun/reference/delete_branch.md)
  : delete branch in Github repo
- [`get_branch_info_from_gh()`](https://pip-technical-team.github.io/pipfun/reference/get_branch_info_from_gh.md)
  : Get info of a branch in a GitHub repo
- [`get_file_from_gh()`](https://pip-technical-team.github.io/pipfun/reference/get_file_from_gh.md)
  : Get file from Github
- [`get_file_info_from_gh()`](https://pip-technical-team.github.io/pipfun/reference/get_file_info_from_gh.md)
  : Get info of a file or files within a folder in a Github repo
- [`get_github_creds()`](https://pip-technical-team.github.io/pipfun/reference/get_github_creds.md)
  : make sure your GITHUB credentials are properly setup
- [`get_repo_branches()`](https://pip-technical-team.github.io/pipfun/reference/get_repo_branches.md)
  : Get branches from a GitHub repository
- [`load_all_from_gh()`](https://pip-technical-team.github.io/pipfun/reference/load_all_from_gh.md)
  : Get all files from folder in Github
- [`load_from_gh()`](https://pip-technical-team.github.io/pipfun/reference/load_from_gh.md)
  : Load Data from github. This function is inspired from the gh
  package.
- [`merge_branch_into()`](https://pip-technical-team.github.io/pipfun/reference/merge_branch_into.md)
  : Merge a Source Branch into a Target Branch
- [`save_to_gh()`](https://pip-technical-team.github.io/pipfun/reference/save_to_gh.md)
  : Save to GitHub
- [`update_branches()`](https://pip-technical-team.github.io/pipfun/reference/update_branches.md)
  : Update Branches of a GitHub Repository

## Package and environment tools

- [`add_gls_to_env()`](https://pip-technical-team.github.io/pipfun/reference/add_gls_to_env.md)
  : Add gls list to the global envirnment. To be used in zzz.R in other
  packages
- [`check_pkg_active()`](https://pip-technical-team.github.io/pipfun/reference/check_pkg_active.md)
  : Check if a package is loaded or attached
- [`get_from_pipenv()`](https://pip-technical-team.github.io/pipfun/reference/get_from_pipenv.md)
  : Get a value from .pipenv
- [`get_pipenv()`](https://pip-technical-team.github.io/pipfun/reference/get_pipenv.md)
  : Get the entire .pipenv environment
- [`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md)
  : Create global variables for PIP data management
- [`set_in_pipenv()`](https://pip-technical-team.github.io/pipfun/reference/set_in_pipenv.md)
  : Set a value in .pipenv

## Other functions and data

- [`all_args()`](https://pip-technical-team.github.io/pipfun/reference/all_args.md)
  : Get all arguments of calling function
- [`create_dir()`](https://pip-technical-team.github.io/pipfun/reference/create_dir.md)
  [`remove_dir()`](https://pip-technical-team.github.io/pipfun/reference/create_dir.md)
  : Create directories in folder
- [`get_pip_aliases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_aliases.md)
  : Retrieve stamp aliases registered for PIP folders
- [`get_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_folders.md)
  : Retrieve folder paths registered for the active PIP working release
- [`inspect_args()`](https://pip-technical-team.github.io/pipfun/reference/inspect_args.md)
  : Argument Inspector
- [`is_private_repo()`](https://pip-technical-team.github.io/pipfun/reference/is_private_repo.md)
  : check if the Repo is private or not
- [`new_secret()`](https://pip-technical-team.github.io/pipfun/reference/new_secret.md)
  : Constructor of secret.
- [`pip_sign_save()`](https://pip-technical-team.github.io/pipfun/reference/pip_sign_save.md)
  : Save PIP data
- [`pipfun`](https://pip-technical-team.github.io/pipfun/reference/pipfun.md)
  : pipfun: A common place for crossed-packages functions in PIP
- [`pipinstall()`](https://pip-technical-team.github.io/pipfun/reference/pipinstall.md)
  : Install PIP packages.
- [`print(`*`<pip_boards>`*`)`](https://pip-technical-team.github.io/pipfun/reference/print.pip_boards.md)
  : Print method for pip_boards S3 class
- [`print(`*`<secret>`*`)`](https://pip-technical-team.github.io/pipfun/reference/print.secret.md)
  : S# method for secret
- [`set_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/set_pip_folders.md)
  : Create and return directory paths for a PIP release
