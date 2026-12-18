# Get the survey model record for a scoring specification

The survey counterpart of
[`get_model_record()`](https://levante-framework.github.io/levantemodels/reference/get_model_record.md).
Each record is read once per session and then reused; passing a
different `registry_dir` clears the cache.

## Usage

``` r
get_survey_model_record(spec, registry_dir)
```

## Arguments

- spec:

  Scoring specification (list with names `survey_type`, `survey_model`,
  `model_type`, `invariance`), e.g. from
  [`get_survey_model_spec()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_spec.md).

- registry_dir:

  Registry directory returned by
  [`fetch_survey_registry_dir()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_registry_dir.md).

## Value

Model record: a list with `scheme`, `meta` and (scheme B) `partable`.
