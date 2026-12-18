# Score survey data from one dataset with one survey model record

The survey counterpart of
[`score_irt()`](https://levante-framework.github.io/levantemodels/reference/score_irt.md):
EBM factor scores (`lavaan::lavPredict(method = "EBM")`) from a
single-group model rebuilt from the record's parameter table, for the
scoring group named in `spec` (or, for a new site, the pooled model of
all groups: latent mean and covariance of the equally weighted mixture
of the groups, as
[`pooled_group_model()`](https://levante-framework.github.io/levantemodels/reference/pooled_group_model.md)
for IRT, and every other parameter averaged over the groups, in the
theta parameterization, so that the item residual variances are
averaged). The scorer is chosen from `rec$scheme` (`scorer_<scheme>()`).

## Usage

``` r
score_survey_cfa(surveys, spec, rec, survey_items)
```

## Arguments

- surveys:

  Long survey data from one dataset (and one survey type), as returned
  by
  [`process_surveys()`](https://levante-framework.github.io/levantemodels/reference/process_surveys.md) +
  [`link_surveys()`](https://levante-framework.github.io/levantemodels/reference/link_surveys.md).
  Must have columns
  `team, dataset, survey_type, survey_part, survey_id, respondent_id, child_id, age, survey_timestamp, question, value`
  (`value` numeric).

- spec:

  Scoring specification from
  [`get_survey_model_spec()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_spec.md).

- rec:

  Model record from
  [`get_survey_model_record()`](https://levante-framework.github.io/levantemodels/reference/get_survey_model_record.md).

- survey_items:

  Survey item metadata the data were processed with (e.g.
  [`fetch_survey_items()`](https://levante-framework.github.io/levantemodels/reference/fetch_survey_items.md));
  used to check reverse-coding flags.

## Value

tibble with one row per unit x factor (columns
`team, dataset, scoring_group, new_site, survey_type, survey_part, survey_id, respondent_id, child_id, age, survey_timestamp, survey_model, lv, factor, score, n_items_answered, n_factor_items_answered, n_items, exclusion, score_type, scoring_model, registry_version, scheme`);
the data-prep summary is attached as attribute `"info"`. When nothing is
scored, an empty tibble with attribute `"skip_reason"`.

## Details

Every unit (survey, or survey x child for child-specific caregiver
parts) of the model's survey part gets one row per factor. `exclusion`
is `"no_items"` (no item of the model answered), `"incomplete_items"`
(listwise models: any item missing) or `"no_factor_items"` (none of this
factor's own items answered); `score` is `NA` for excluded rows. A value
that is not one of the item's response options stops scoring.
