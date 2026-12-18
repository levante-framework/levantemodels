# Get the scoring specification in scoring_table for a given task + language

The scoring table has one row per task and language, or for a task
scored with the same model in every language (multigroup models), one
row with a blank (`NA`) language. (From `levante_metadata_scoring` v2_6;
earlier versions had one row per task and dataset and need levantemodels
0.1.0.)

## Usage

``` r
get_model_spec(score_task, score_language, scoring_table)
```

## Arguments

- score_task:

  string indicating task

- score_language:

  string indicating language, as in the trial `language` column (e.g.
  `"es-CO"`); matched case-insensitively, since the scoring table has
  lowercase languages (e.g. `"es-co"`)

- scoring_table:

  tibble returned by fetch_scoring_table()

## Value

list with entries item_task, language, model_set, subset, itemtype,
nfact, invariance, or NULL if the table has no row for the task +
language and no blank-language row for the task
