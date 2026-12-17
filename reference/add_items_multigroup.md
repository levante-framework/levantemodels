# Add new items to a scalar multigroup model

Estimates parameters for items in `task_data` that aren't in `mod_rec`,
with every parameter of the model's items and groups held fixed at its
value in `mod_rec` (fixed item parameter calibration), and returns a
[ModelRecord](https://levante-framework.github.io/levantemodels/reference/ModelRecord-class.md)
of the model with the new items added. The scale is that of `mod_rec`,
so the existing items' parameters and the existing runs' scores don't
change. Nothing is written to disk.

## Usage

``` r
add_items_multigroup(
  mod_rec,
  task_data,
  task,
  group,
  priors = NULL,
  min_runs = 100,
  slope_classes = NULL
)
```

## Arguments

- mod_rec:

  ModelRecord object for a scalar multigroup model

- task_data:

  nested task data with a `chance` column in `data` (the new items'
  lower asymptotes)

- task:

  one value in item_task

- group:

  variable whose values are the new groups (string or bare variable);
  can be a column of either `task_data` or the nested `data`. None of
  its values can already be groups in `mod_rec`.

- priors:

  list of priors, where names are parameter names (e.g. d, a1) and
  values are vectors of length 3 (priorType, val1, val2), e.g.
  `list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3))`

- min_runs:

  minimum number of runs for a new group of its own; groups with fewer
  runs are pooled into `"(other)"`

- slope_classes:

  for a model with slope classes, a function taking a vector of item
  UIDs and returning each one's slope class (e.g.
  [`sds_slope_classes()`](https://levante-framework.github.io/levantemodels/reference/sds_slope_classes.md));
  `NULL` (default) gives every new item its own slope

## Value

ModelRecord object. Its `fit` list has `added_items` (each new item's
parameters, difficulty with its standard error (with a normal prior on
`d`, the posterior standard deviation), and numbers of instances,
responses and runs), `added_groups` (accumulated as in
[`add_groups_multigroup()`](https://levante-framework.github.io/levantemodels/reference/add_groups_multigroup.md))
and `no_var_items` (each item left out for having one response value:
its numbers of responses and runs, and that value, 0 or 1). If no new
item has more than one response value, `mod_rec` is returned with only
`no_var_items` added.

## Details

The new items are estimated from every run that answered them: runs in
the record's calibration data keep their calibration responses, with
their responses to the new items added, and other runs are added with
their responses to both the model's items and the new items. The model's
items anchor the new items on the scale. A run in a group of `mod_rec`
has that group's fixed latent distribution. Runs in other groups are
added as new groups whose latent means and variances are estimated
together with the new items: one group per value of `group` with at
least `min_runs` runs, and the smaller ones pooled into one group,
`"(other)"`. If `"(other)"` has fewer than `min_runs` runs too, its
distribution is fixed at the mean and variance of the pooled prior of
the model's original groups (the equal-weight mixture of their
distributions; see
[`pooled_group_model()`](https://levante-framework.github.io/levantemodels/reference/pooled_group_model.md)),
and it isn't listed in `added_groups`.

New items are parameterized as the model's items are: a Rasch model's
new items get a difficulty, a 2PL model's a difficulty and a slope, and
a model with slope classes (`mod_rec@fit$slope_classes`) gives a new
item in a known class that class's slope (fixed) and a new item in no
known class its own. The new items' classes come from `slope_classes`.
Every new item's lower asymptote is fixed at its `chance`. Its instances
(repeated presentations, numbered by
[`dedupe_items()`](https://levante-framework.github.io/levantemodels/reference/dedupe_items.md))
share its parameters, which are equal across groups (scalar invariance).
`priors` apply to the new items' parameters, as in
[`fit_task_models_multigroup()`](https://levante-framework.github.io/levantemodels/reference/fit_task_models_multigroup.md).

Items whose responses all have the same value (all correct or all
incorrect) can't be estimated and break the model, so they are left out
and tabulated in `mod_rec@fit$no_var_items` instead, for difficulties
set by hand. Instances of an estimated item with no variance of their
own are left out too, as in fitting. Responses to instances of the
model's items that the model doesn't have (e.g. a third presentation
where it has two) are dropped. This assumes scalar invariance holds for
the new items and does not test it.
