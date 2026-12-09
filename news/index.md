# Changelog

## pipfun 1.0.2

- Resolve `pipfun.main_dir` at package load time and repair missing or
  root-less defaults from `PIP_ROOT_DIR` during working-release setup.
  Keep the resolved option synchronized with the active repository paths
  for downstream packages.
- Initialize shared globals without a legacy vintage in
  [`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md).
  Honor `create_dir = FALSE` for all vintage forms in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md)
  while preserving explicit directory creation for the v1 pipeline.
- Register and remove releases through GitHub metadata only. Retire the
  internal `create_aux_dir()`, `create_pc_dir()`, `remove_aux_dir()`,
  and `remove_pc_dir()` helpers without deleting any existing local
  data.
- Deprecate the unused directory and PPP arguments of release
  management. Preserve the existing result list, including
  `$release_info`. The retired `aux_dir` and `pc_dir` fields remain
  present as `NULL`.
- Require the configured password for every PROD release removal,
  including when `confirm_remove = TRUE`, and reject removal if that
  password is not configured.

## pipfun 1.0.1

- Add
  [`log_save_checkpoint()`](https://pip-technical-team.github.io/pipfun/reference/log_save_checkpoint.md)
  for stage-specific `piplog` persistence with checkpoint metadata.
- Validate checkpoint names and stages, protect canonical metadata,
  support custom metadata, and persist repeated unchanged checkpoints.

## pipfun 1.0.0

## pipfun 0.3.11

- Fix tests of branch management.

## pipfun 0.3.10

- Add `pip_master_inventory` to pip boards.

## pipfun 0.3.9

- Add `dlw_metadata` to pip boards.

## pipfun 0.3.8

- new board structure of aux data and metadata. now it has to boards:
  aux_data and aux_metadata.

## pipfun 0.3.7

- deprecate `path` in
  [`log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.md).
  Now we use pins boards.
- Fix issue with logging system and its helpers.

## pipfun 0.3.6

- Add tests and add functionality to retrieve specif boards in
  `get_pins_boards()`

## pipfun 0.3.5

- Fix big bug

## pipfun 0.3.4

- Include pins boards in working release. Now, they can be retrieve with
  `get_pins_boards()`

## pipfun 0.3.3

- Fix all tests

## pipfun 0.3.2

- Fix issue with logmeta and arg in logging system.

## pipfun 0.3.1

- add layers for security before deleting releases folders

## pipfun 0.3.0

## pipfun 0.2.2

- Add full battery of functions for the logging system. Refer to the
  vignette to learn more about them.

## pipfun 0.2.1

- add get_wrk_release()

- add GH_PASS to Renviron non-interactive session

## pipfun 0.2.0

From 0.2.0 onward the development is the new PIP pipeline and should be
merged into DEV_v2

## pipfun 0.1.0

- add new suit of function to interact with GitHub.

## pipfun 0.0.2

- Add
  [`check_pkg_active()`](https://pip-technical-team.github.io/pipfun/reference/check_pkg_active.md)
  to check if package is active

- Change max country and years in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md)

- Add
  [`save_to_gh()`](https://pip-technical-team.github.io/pipfun/reference/save_to_gh.md)
  function

- add `convert_df_to_base64()` from `{pipaux}`

## pipfun 0.0.1

- Add `save_to_gh` function
- add checks for active package
  [`check_pkg_active()`](https://pip-technical-team.github.io/pipfun/reference/check_pkg_active.md)
