# Score

Scores one task's trials from one dataset. The model comes from the
scoring table row for the task and the trials' language, or the task's
blank-language row (used for every language), so the trials of each
language in the dataset are scored with their own model; runs in a
language with no row are left unscored (with a message). Tasks with no
row in any of the trials' languages are scored by their custom scorer
(sre), if any.

## Usage

``` r
score(
  task,
  dataset,
  trials,
  runs,
  scoring_table,
  registry_dir = NULL,
  exclusions = NULL
)
```

## Arguments

- task:

  task

- dataset:

  dataset

- trials:

  trial data from one task and one dataset, with a `language` column

- runs:

  run data from one task and one dataset

- scoring_table:

  tibble returned by fetch_scoring_table()

- registry_dir:

  redivis directory returned by fetch_registry_dir(), used for scoring
  table rows with no `registry_version`

- exclusions:

  optional exclusion table (e.g. from fetch_exclusions()), applied to
  trials with apply_exclusions() before scoring
