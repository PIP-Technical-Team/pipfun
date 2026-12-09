# Create directories in folder

This function is an informative wrapper around
[fs::dir_create](https://fs.r-lib.org/reference/create.html)

## Usage

``` r
create_dir(wdir, dirs, verbose = getOption("pipfun.verbose"))

remove_dir(wdir, dirs, verbose = getOption("pipfun.verbose"))
```

## Arguments

- wdir:

  chracter: working directory path

- dirs:

  chracter: directories to be created inside or removed from `wdir`

- verbose:

  logical: print directory messages when `TRUE`. Defaults to
  `getOption("pipfun.verbose")`.

## Value

logical vector. the names of the elements correspond to the directory
paths
