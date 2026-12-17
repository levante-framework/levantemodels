# Add new items to a single group model

The counterpart of
[`add_items_multigroup()`](https://levante-framework.github.io/levantemodels/reference/add_items_multigroup.md)
for a single group model, such as a by-language model: estimates
parameters for items in `task_data` that aren't in `mod_rec`, with every
parameter of the model's items and its latent distribution held fixed,
and returns a
[ModelRecord](https://levante-framework.github.io/levantemodels/reference/ModelRecord-class.md)
of the model with the new items added. Every run that answered a new
item is under the model's latent distribution. Data preparation, the new
items' parameterization, items with one response value and the returned
`fit` entries (without `added_groups`) are as in
[`add_items_multigroup()`](https://levante-framework.github.io/levantemodels/reference/add_items_multigroup.md).

## Usage

``` r
add_items_pooled(
  mod_rec,
  task_data,
  task,
  priors = NULL,
  subset_var = NULL,
  subset_val = NULL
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

- priors:

  list of priors, where names are parameter names (e.g. d, a1) and
  values are vectors of length 3 (priorType, val1, val2), e.g.
  `list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3))`

- subset_var, subset_val:

  variable (a column of `task_data` or the nested `data`) and value to
  subset `task_data` to, e.g. `"language"` and the model's language;
  `NULL` (default) uses all of it

## Value

ModelRecord object
