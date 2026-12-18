# Get info of a file or files within a folder in a Github repo

Get info of a file or files within a folder in a Github repo

## Usage

``` r
get_file_info_from_gh(
  owner = getOption("pipfun.ghowner"),
  repo,
  branch = "main",
  file_path
)
```

## Arguments

- owner:

  character: owner of repo

- repo:

  character: repository name

- branch:

  character: branch where the file or folder is

- file_path:

  character: file or folder path

## Value

Complete response from GET method of Github API

## Examples

``` r
get_file_info_from_gh(owner     = getOption("pipfun.ghowner"),
                      repo      = "pip_info",
                      file_path = "releases.csv",
                      branch    = "releases")
#> Git credentials are missing or invalid in non-interactive mode.
#> Error in gh::gh("GET /repos/{owner}/{repo}/contents/{file_path}", owner = owner,     repo = repo, file_path = file_path, .params = list(ref = branch),     .token = creds$password): GitHub API error (403): API rate limit exceeded for 3.42.157.110. (But
#> here's the good news: Authenticated requests get a higher rate limit. Check out
#> the documentation for more details.)
#> ℹ Read more at
#>   <https://docs.github.com/rest/overview/resources-in-the-rest-api#rate-limiting>

get_file_info_from_gh(owner     = getOption("pipfun.ghowner"),
                      repo      = "pipfaker",
                      file_path = "data/20240627_2017_01_02_PROD/_aux",
                      branch    = "aux_estimations")
#> Git credentials are missing or invalid in non-interactive mode.
#> Error in gh::gh("GET /repos/{owner}/{repo}/contents/{file_path}", owner = owner,     repo = repo, file_path = file_path, .params = list(ref = branch),     .token = creds$password): GitHub API error (403): API rate limit exceeded for 3.42.157.110. (But
#> here's the good news: Authenticated requests get a higher rate limit. Check out
#> the documentation for more details.)
#> ℹ Read more at
#>   <https://docs.github.com/rest/overview/resources-in-the-rest-api#rate-limiting>
```
