# Fetch the survey scoring table

The survey counterpart of
[`fetch_scoring_table()`](https://levante-framework.github.io/levantemodels/reference/fetch_scoring_table.md):
one row per `survey_type` x `survey_model` x `dataset`, naming the CFA
model that scores that dataset and the model group (`scoring_group`) to
score it with.

## Usage

``` r
fetch_survey_scoring_table(version = "current", path = NULL)
```

## Arguments

- version:

  Version tag of the `levante_metadata_scoring` dataset (`"current"` =
  latest release, `"next"` = the unreleased draft).

- path:

  Optional path to a local csv copy of the table (for offline checks).
  If given, `version` is ignored and no `redivis_source` column is
  added.

## Value

tibble with columns `survey_type`, `survey_model`, `dataset`, `team`,
`model_type`, `invariance`, `scoring_group`, `new_site` (logical), and
`redivis_source` when read from Redivis.

## Examples

``` r
if (FALSE) { # \dontrun{
survey_scoring_table <- fetch_survey_scoring_table()
} # }
```
