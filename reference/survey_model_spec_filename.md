# Convert a survey model spec to its registry filename

The survey counterpart of
[`model_spec_filename()`](https://levante-framework.github.io/levantemodels/reference/model_spec_filename.md).
Two levels,
`{survey_type}/{survey_model}_{model_type}_{invariance}.rds`: unlike
IRT, each survey model has a single version, so there are no model_set /
subset folders.

## Usage

``` r
survey_model_spec_filename(spec)
```

## Arguments

- spec:

  Scoring specification (list with names `survey_type`, `survey_model`,
  `model_type`, `invariance`), e.g. from
  [`get_survey_model_spec()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_spec.md).

## Value

Filename (string) relative to the registry directory.
