# Get the survey scoring specification for one model and dataset

The survey counterpart of
[`get_model_spec()`](https://levante-framework.github.io/levantemodels/reference/get_model_spec.md).
Unlike it, a duplicated table row is an error (instead of silently not
scoring).

## Usage

``` r
get_survey_model_spec(survey_type, survey_model, dataset, scoring_table)
```

## Arguments

- survey_type:

  Survey type (`"child"` or `"caregiver"`).

- survey_model:

  Survey model name (e.g. `"parenting"`).

- dataset:

  Dataset name.

- scoring_table:

  Tibble returned by
  [`fetch_survey_scoring_table()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_scoring_table.md).

## Value

The table row as a list, or `NULL` if the table has no row.
