# Fetch the survey model registry directory

The survey counterpart of
[`fetch_registry_dir()`](https://levante-framework.github.io/levantemodels/reference/fetch_registry_dir.md):
the file index of survey model records
(`{survey_type}/{survey_model}_{model_type}_{invariance}.rds`).

## Usage

``` r
fetch_survey_registry_dir(version = "current", path = NULL)
```

## Arguments

- version:

  Version tag of the `levante_metadata_scoring` dataset (`"current"` =
  latest release, `"next"` = the unreleased draft).

- path:

  Optional path to a local folder with the same layout (for offline
  checks). If given, `version` is ignored.

## Value

A Redivis Directory object, or the normalized local path (character).
