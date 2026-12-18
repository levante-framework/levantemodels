# Score every survey model for every dataset in the data

Nests the surveys by `survey_type` x `dataset`, crosses them with the
models the scoring table lists for that `survey_type` x `dataset`, and
scores each pair with
[`score_survey()`](https://levante-framework.github.io/levantemodels/reference/score_survey.md).
The table rows that will be used are checked first: required columns,
one row per `survey_type` x `survey_model` x `dataset`, record files
present, and the scoring group matching the row's team (or `"pooled"`
for a new site); a problem stops scoring.

## Usage

``` r
score_surveys(surveys, scoring_table, registry_dir, survey_items)
```

## Arguments

- surveys:

  Long survey data of any survey types and datasets, as returned by
  [`process_surveys()`](https://levante-framework.github.io/levantemodels/reference/process_surveys.md) +
  [`link_surveys()`](https://levante-framework.github.io/levantemodels/reference/link_surveys.md);
  every `survey_type` x `dataset` in it is scored. Must have the columns
  listed in
  [`score_survey_cfa()`](https://levante-framework.github.io/levantemodels/reference/score_survey_cfa.md).

- scoring_table:

  Tibble returned by
  [`fetch_survey_scoring_table()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_scoring_table.md).

- registry_dir:

  Registry directory returned by
  [`fetch_survey_registry_dir()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_registry_dir.md).

- survey_items:

  Survey item metadata the data were processed with (e.g.
  [`fetch_survey_items()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_items.md));
  used to check reverse-coding flags.

## Value

list with

- `survey_scores`: one row per unit x factor (see
  [`score_survey_cfa()`](https://levante-framework.github.io/levantemodels/reference/score_survey_cfa.md));

- `info`: data-prep summary per model x dataset;

- `unscored`: what was not scored and why (survey_type x dataset pairs
  with no table row, and table models with none of their items in that
  dataset's data).

## Details

Child-specific caregiver surveys without a linked child get `dataset`
`NA` from
[`link_surveys()`](https://levante-framework.github.io/levantemodels/reference/link_surveys.md);
they appear in `unscored` with `dataset` `NA`.

## Examples

``` r
if (FALSE) { # \dontrun{
res <- score_surveys(surveys, fetch_survey_scoring_table(),
                     fetch_survey_registry_dir(), fetch_survey_items())
res$survey_scores
} # }
```
