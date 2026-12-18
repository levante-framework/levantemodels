# Given trial data and model record, score data from corresponding model

Given trial data and model record, score data from corresponding model

## Usage

``` r
score_irt(trial_data_task, mod_spec, mod_rec, method = "EAP")
```

## Arguments

- trial_data_task:

  trial data from one task and one dataset

- mod_spec:

  list with entries item_task, language, model_set, subset, itemtype,
  nfact, invariance

- mod_rec:

  ModelRecord object

- method:

  fscores estimation method, e.g. "EAP" (default) or "ML"; see
  mirt::fscores()

## Value

tibble with scores, one row per run: `run_id`, `score`, `score_se`,
`score_n_items` (number of distinct items the run responded to among the
model's items), `score_n_responses` (number of responses to the model's
items, counting repeats of an item), `score_type`, `scoring_model`,
`registry_version`
