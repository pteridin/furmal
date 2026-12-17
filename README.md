# furmal

<!-- badges: start -->
[![R-CMD-check](https://github.com/pteridin/furmal/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/pteridin/furmal/actions/workflows/R-CMD-check.yaml)
[![release](https://github.com/pteridin/furmal/actions/workflows/release.yaml/badge.svg)](https://github.com/pteridin/furmal/actions/workflows/release.yaml)
[![Codecov test coverage](https://codecov.io/gh/pteridin/furmal/graph/badge.svg?branch=main)](https://app.codecov.io/gh/pteridin/furmal?branch=main)
<!-- badges: end -->

The goal of furmal is to ... *(describe the package in one or two sentences)*.

## Installation

You can install the development version of furmal from a local checkout:

``` r
# install.packages("devtools")
devtools::install()
```

Or, once the repository is on GitHub:

``` r
# install.packages("pak")
pak::pak("pteridin/furmal")
```

## Example

``` r
library(furmal)
hello("world")
#> [1] "Hello, world!"
```

## Development

``` r
devtools::load_all()   # load the package for interactive work
devtools::document()   # regenerate NAMESPACE and man/ from roxygen comments
devtools::test()       # run the testthat suite
devtools::check()      # full R CMD check
```

Check test coverage locally with `covr::report()`.

### Continuous integration

- **Every pull request** (and every push to `main`) runs R CMD check, including
  the testthat suite, on macOS, Windows and Ubuntu. Merging into `main` is
  blocked until the `R-CMD-check` status check passes.
- **Every version tag** (`v*`, on a commit on `main`, matching the DESCRIPTION
  version) runs R CMD check and covr coverage (reported to Codecov), builds the
  source package and publishes it as a GitHub release.

To release:

``` r
usethis::use_version("minor")   # bump Version and NEWS.md heading
```

``` sh
git commit -am "Release v0.1.0"
git tag v0.1.0
git push origin main --tags
```

Code is formatted with [Air](https://posit-dev.github.io/air/): run `air format .`.

## License

MIT © Tobias Heidler
