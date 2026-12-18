# Tests for score()'s routing: it sends each language's trials to IRT scoring
# when the scoring table has a spec for (task, language), to a custom scorer
# (sre) when no language has one, and returns NULL when nothing applies. get_model_record() is mocked so the IRT
# path does not touch the registry.

test_that("score() routes to IRT scoring when a model spec matches", {
  fx <- irt_fixture_2pl()
  scoring_table <- tibble::as_tibble(fx$spec)

  local_mocked_bindings(get_model_record = function(spec, registry_dir) fx$mod_rec)

  scored <- suppressMessages(
    score("test", "all", fx$trials, runs = NULL,
          scoring_table = scoring_table, registry_dir = NULL)
  )

  expect_equal(nrow(scored), length(fx$run_ids))
  expect_true(all(scored$score_type == "ability"))
})

test_that("score() scores each language with its own spec and skips unmatched ones", {
  fx <- irt_fixture_2pl()
  # three languages: two map to (different) specs, one has no row
  langs <- rep_len(c("en-US", "en-GB", "nl-NL"), length(fx$run_ids))
  trials <- fx$trials |>
    dplyr::mutate(language = langs[match(.data$run_id, fx$run_ids)])
  scoring_table <- dplyr::bind_rows(
    tibble::as_tibble(fx$spec),
    tibble::as_tibble(fx$spec) |> dplyr::mutate(language = "en-gb", subset = "other")
  )

  used_specs <- list()
  local_mocked_bindings(get_model_record = function(spec, registry_dir) {
    used_specs[[length(used_specs) + 1]] <<- spec
    fx$mod_rec
  })

  scored <- suppressMessages(
    score("test", "all", trials, runs = NULL,
          scoring_table = scoring_table, registry_dir = NULL)
  )

  expect_setequal(scored$run_id, fx$run_ids[langs != "nl-NL"])
  expect_setequal(purrr::map_chr(used_specs, "language"), c("en-US", "en-gb"))
  # same model and data, so scores match scoring the languages together
  together <- suppressMessages(score_irt(fx$trials, fx$spec, fx$mod_rec))
  expect_equal(scored$score, together$score[match(scored$run_id, together$run_id)])
  expect_equal(unique(scored$scoring_model[scored$run_id %in% fx$run_ids[langs == "en-GB"]]),
               "test_other_2PL_f1_scalar")
})

test_that("score() routes to the custom sre scorer when no spec matches", {
  # scoring table with no row for sre
  scoring_table <- tibble::tibble(item_task = "math", language = "es-CO")
  # score_sre() needs dataset, run_id, timestamp, correct; runs shorter than
  # 30 seconds are dropped, and the two runs need different net scores so the
  # within-dataset z-scaling is defined
  trials <- tibble::tibble(
    run_id = rep(c("a", "b"), each = 2),
    dataset = "co",
    language = "es-CO",
    timestamp = rep(as.POSIXct(c("2025-03-01 12:00:00", "2025-03-01 12:00:40")), 2),
    correct = c(TRUE, TRUE, TRUE, FALSE)
  )

  scored <- suppressMessages(
    score("sre", "any", trials, runs = NULL,
          scoring_table = scoring_table, registry_dir = NULL)
  )

  expect_true(all(scored$score_type == "guessing_adjusted_rate_scaled"))
})

test_that("score() returns NULL when no scoring method applies", {
  scoring_table <- tibble::tibble(item_task = "math", language = "es-CO")

  scored <- suppressMessages(
    score("not_a_task", "any", trials = NULL, runs = NULL,
          scoring_table = scoring_table, registry_dir = NULL)
  )

  expect_null(scored)
})
