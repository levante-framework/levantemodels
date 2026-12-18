# Link household caregiver survey scores to children

Household (`general`) caregiver factors are scored once per respondent
survey (`child_id` is `NA`); this copies each such score to every child
that survey is linked to, with that child's `age`. Use the unlinked
scores for anything about caregivers; use the linked ones only to join
caregiver scores onto child-level data.

## Usage

``` r
link_survey_scores(survey_scores, surveys)
```

## Arguments

- survey_scores:

  `survey_scores` from
  [`score_surveys()`](https://levante-framework.github.io/levantemodels/reference/score_surveys.md).

- surveys:

  The long survey data that were scored (with `child_id` from
  [`link_surveys()`](https://levante-framework.github.io/levantemodels/reference/link_surveys.md)).

## Value

`survey_scores` in which each household row is replaced by one copy per
linked child (column `linked_from_household` = `TRUE`); household rows
whose survey has no linked child are kept as they are (`child_id` `NA`,
`linked_from_household` = `FALSE`). Rows that already have a `child_id`
are kept unchanged.
