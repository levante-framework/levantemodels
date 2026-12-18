# Score one survey model for one dataset

The survey counterpart of
[`score()`](https://levante-framework.github.io/levantemodels/reference/score.md):
looks up the scoring-table row, checks the row (the same row checks as
[`score_surveys()`](https://levante-framework.github.io/levantemodels/reference/score_surveys.md)),
gets the model record and scores the dataset's surveys of that type with
[`score_survey_cfa()`](https://levante-framework.github.io/levantemodels/reference/score_survey_cfa.md).
Unlike
[`score_surveys()`](https://levante-framework.github.io/levantemodels/reference/score_surveys.md),
it cannot check that no survey belongs to more than one dataset (it sees
one dataset only); use
[`score_surveys()`](https://levante-framework.github.io/levantemodels/reference/score_surveys.md)
for a whole notebook's data.

## Usage

``` r
score_survey(
  survey_type,
  survey_model,
  dataset,
  surveys,
  scoring_table,
  registry_dir,
  survey_items
)
```

## Arguments

- survey_type:

  Survey type (`"child"` or `"caregiver"`).

- survey_model:

  Survey model name (e.g. `"parenting"`).

- dataset:

  Dataset name.

- surveys:

  Long survey data (may contain other survey types and datasets; they
  are filtered out).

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

Score tibble as from
[`score_survey_cfa()`](https://levante-framework.github.io/levantemodels/reference/score_survey_cfa.md),
or `NULL` if the table has no row for this model and dataset.

## Examples

``` r
if (FALSE) { # \dontrun{
scoring_table <- fetch_survey_scoring_table()
registry_dir <- fetch_survey_registry_dir()
survey_items <- fetch_survey_items()
scores <- score_survey("caregiver", "parenting", "pilot_mpieva_de_main",
                       surveys, scoring_table, registry_dir, survey_items)
} # }
```
