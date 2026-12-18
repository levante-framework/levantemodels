# levantemodels

Internal R tooling for LEVANTE data **processing and psychometric
modeling**. This package holds the model intermediates — trial recoding,
the IRT scoring pipeline, the model registry, and the `ModelRecord`
class.

For **loading** LEVANTE data into R (the user-facing `get_*` functions),
see the companion
[`levante`](https://github.com/levante-framework/levante-r) package.
`levantemodels` is internally-facing tooling; it queries Redivis
directly and doesn’t depend on `levante`.

Some useful links:

- [An overview of the LEVANTE
  project](https://researcher.levante-network.org/overview).
- [Details about LEVANTE’s scoring and
  psychometrics](https://researcher.levante-network.org/measures/scoring-and-psychometrics).
- [Details about the LEVANTE child
  tasks](https://researcher.levante-network.org/measures/direct-child-measures).

## Installation

``` r

# install.packages("devtools") # if you need the devtools package
devtools::install_github("levante-framework/levantemodels")
```

## What’s here

- **Data processing** —
  [`process_trials()`](https://levante-framework.github.io/levantemodels/reference/process_trials.md),
  [`process_runs()`](https://levante-framework.github.io/levantemodels/reference/process_runs.md),
  [`process_surveys()`](https://levante-framework.github.io/levantemodels/reference/process_surveys.md),
  [`process_participants()`](https://levante-framework.github.io/levantemodels/reference/process_participants.md).
- **Trial recoding** —
  [`recode_trials()`](https://levante-framework.github.io/levantemodels/reference/recode_trials.md)
  makes loaded trial data scoring-ready (slider thresholding, Hearts &
  Flowers / SDS / ToM recodes, item-key fixes).
- **IRT model fitting** —
  [`fit_task_models_pooled()`](https://levante-framework.github.io/levantemodels/reference/fit_task_models_pooled.md)
  for SingleGroup models and
  [`fit_task_models_multigroup()`](https://levante-framework.github.io/levantemodels/reference/fit_task_models_multigroup.md)
  for MultiGroup models, along with iteration wrappers and helper
  functions for prepping data and accompanying objects.
- **IRT scoring** —
  [`score()`](https://levante-framework.github.io/levantemodels/reference/score.md)
  /
  [`score_irt()`](https://levante-framework.github.io/levantemodels/reference/score_irt.md),
  and the model registry accessors
  [`fetch_scoring_table()`](https://levante-framework.github.io/levantemodels/reference/fetch_scoring_table.md),
  `fetch_registry_table()`,
  [`fetch_registry_dir()`](https://levante-framework.github.io/levantemodels/reference/fetch_registry_dir.md).
- **Survey scoring**:
  [`score_surveys()`](https://levante-framework.github.io/levantemodels/reference/score_surveys.md)
  /
  [`score_survey()`](https://levante-framework.github.io/levantemodels/reference/score_survey.md)
  /
  [`score_survey_cfa()`](https://levante-framework.github.io/levantemodels/reference/score_survey_cfa.md)
  give EBM factor scores for the child and caregiver surveys from
  multigroup CFA models (lavaan), with the survey scoring table and
  model registry accessors
  [`fetch_survey_scoring_table()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_scoring_table.md),
  [`fetch_survey_registry_dir()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_registry_dir.md),
  [`get_survey_model_spec()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_spec.md),
  [`get_survey_model_record()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_record.md);
  [`link_survey_scores()`](https://levante-framework.github.io/levantemodels/reference/link_survey_scores.md)
  attaches household caregiver scores to children.
- **The `ModelRecord` class** and its accessors
  ([`items()`](https://levante-framework.github.io/levantemodels/reference/ModelRecord.md),
  [`model_vals()`](https://levante-framework.github.io/levantemodels/reference/ModelRecord.md),
  [`model_class()`](https://levante-framework.github.io/levantemodels/reference/ModelRecord.md),
  [`scores()`](https://levante-framework.github.io/levantemodels/reference/ModelRecord.md)).

See the [Scoring and the model
registry](https://levante-framework.github.io/levantemodels/articles/scoring-and-model-registry.html)
vignette for the full trials → scores pipeline.

See the [Fitting IRT
models](https://levante-framework.github.io/levantemodels/articles/fitting-irt-models.html)
vignette for a walkthrough of the model fitting pipeline.
