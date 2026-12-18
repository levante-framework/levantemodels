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
- **Version:** every change to the package bumps `Version` in
  `DESCRIPTION` in the same PR (or commit), following
  <https://r-pkgs.org/lifecycle.html#sec-lifecycle-version-number>:
  always three components, `<major>.<minor>.<patch>` separated by `.`.
  Bump
  - patch for bug fixes with no new features and no breaking changes;
  - minor for new features and other backward-compatible changes;
  - major for breaking changes, i.e. code that used the package
    correctly stops working or gives different results (a removed
    function or argument, fewer valid inputs, a changed metadata
    format). While the version is below 1.0.0, breaking changes bump
    minor instead. Changes that don’t touch the package (README,
    CLAUDE.md, CI) don’t bump it. Analyses pin levantemodels by commit,
    so the version is how readers tell which changes a pinned build has.
- **Tags:** once a version bump is on `main`, tag that commit
  `v<version>` (annotated, e.g. `git tag -a v0.3.0 <sha> -m "..."`) and
  push the tag. Production (`process_dataset`’s `pre_install.sh`)
  installs levantemodels by tag
  (`install_github("levante-framework/levantemodels@v0.3.0")`). Never
  move or reuse a tag; a fix gets a new version.
