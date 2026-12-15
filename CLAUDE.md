# NA

@../../levante-data-meta/CLAUDE.md

## levantemodels

- **Every new help topic must be listed in `_pkgdown.yml`’s `reference`
  index** (any new exported function, or new `.Rd` file in `man/`). The
  pkgdown CI workflow fails otherwise. After `devtools::document()`,
  check with
  [`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html).
- **Git:** changes go through a branch and a PR by default. Small fixes
  that need no review (e.g. a README or typo fix) can be committed
  straight to `main` and pushed.
