# Unit tests for the registry lookup / model-specification helpers. These build
# the strings and filenames used to locate a fitted model in the registry, so a
# silent change here would point scoring at the wrong (or no) model.

test_that("mod_spec_str() joins non-NA spec fields with underscores", {
  spec <- list(model_set = "multigroup_dataset", subset = "all_items",
               itemtype = "Rasch", nfact = "f1", invariance = "scalar")
  expect_equal(mod_spec_str(spec),
               "multigroup_dataset_all_items_Rasch_f1_scalar")

  # NA fields are dropped
  spec_na <- modifyList(spec, list(invariance = NA, nfact = NA))
  expect_equal(mod_spec_str(spec_na), "multigroup_dataset_all_items_Rasch")
})

test_that("model_spec_filename() builds the registry path", {
  spec <- list(item_task = "math", model_set = "multigroup_dataset",
               subset = "all_items", itemtype = "Rasch", nfact = "f1",
               invariance = "scalar")

  expect_equal(
    as.character(model_spec_filename(spec)),
    "math/multigroup_dataset/all_items/math_Rasch_f1_scalar.rds"
  )
})

test_that("get_model_spec() returns a single-row spec or NULL", {
  scoring_table <- tibble(
    item_task = c("math", "vocab", "math"),
    language = c("es-CO", "es-CO", "en-US"),
    model_set = "multigroup_dataset"
  )

  spec <- get_model_spec("math", "es-CO", scoring_table)
  expect_type(spec, "list")
  expect_equal(spec$item_task, "math")
  expect_equal(spec$language, "es-CO")

  # languages match case-insensitively
  expect_equal(get_model_spec("math", "ES-co", scoring_table)$language, "es-CO")

  # no match -> NULL
  expect_null(get_model_spec("math", "de-DE", scoring_table))
  expect_null(get_model_spec("math", NA, scoring_table))
})

test_that("a blank-language row applies to every language", {
  scoring_table <- tibble(
    item_task = c("math", "vocab", "vocab"),
    language = c(NA, "es-CO", "en-US"),
    subset = c("all_items", "es-CO", "en-US")
  )
  expect_equal(get_model_spec("math", "nl-NL", scoring_table)$subset, "all_items")
  expect_equal(get_model_spec("math", NA, scoring_table)$subset, "all_items")
  expect_null(get_model_spec("vocab", "nl-NL", scoring_table))

  # a task can't have both a blank-language row and a row for the language
  mixed <- tibble(item_task = "math", language = c(NA, "es-CO"))
  expect_error(get_model_spec("math", "es-CO", mixed), "blank-language")
})

test_that("get_model_spec() errors on duplicate rows and per-dataset tables", {
  dup_table <- tibble(item_task = "math", language = c("en-US", "en-US"))
  expect_error(get_model_spec("math", "en-US", dup_table), "2 rows")

  dataset_table <- tibble(item_task = "math", dataset = "co")
  expect_error(get_model_spec("math", "es-CO", dataset_table), "no language column")
})

test_that("translate_invariance() maps mirt invariance terms to shorthand", {
  expect_equal(translate_invariance(""), "configural")
  expect_equal(translate_invariance(c("slopes", "free_var")), "metric")
  expect_equal(
    translate_invariance(c("free_means", "free_var", "intercepts", "slopes")),
    "scalar"
  )
  # an unrecognized set matches nothing
  expect_length(translate_invariance(c("intercepts")), 0)
})
