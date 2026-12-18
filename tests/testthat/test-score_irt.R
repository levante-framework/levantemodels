# Regression test for the score_irt() column-order bug.
#
# mirt::fscores(mod, response.pattern = data) matches the columns of
# response.pattern to the model's items *by position, not by name* (verified:
# reordering named columns changes the returned theta). score_irt() must
# therefore reorder its data to items(mod_rec) before scoring. If it does not,
# each response vector is scored against a permuted item set, producing wrong
# (but plausible-looking) abilities.
#
# The fixture (irt_fixture_2pl, in helper-irt.R) uses a 2PL model with varying
# discrimination: under a Rasch model the raw score is sufficient for EAP, so
# permuting columns of complete data would not change the score and could not
# detect the bug.

test_that("score_irt() reproduces the model's calibration EAP scores", {
  fx <- irt_fixture_2pl()
  scored <- suppressMessages(score_irt(fx$trials, fx$spec, fx$mod_rec))
  gold <- scores(fx$mod_rec)
  joined <- merge(scored, gold, by = "run_id")
  expect_equal(joined$score, joined$ability, tolerance = 0.05)
})

test_that("score_irt() is invariant to the item column order of its input", {
  fx <- irt_fixture_2pl()
  trials_fwd <- fx$trials[order(fx$trials$item_uid), ]
  trials_rev <- fx$trials[order(fx$trials$item_uid, decreasing = TRUE), ]
  scored_fwd <- suppressMessages(score_irt(trials_fwd, fx$spec, fx$mod_rec))
  scored_rev <- suppressMessages(score_irt(trials_rev, fx$spec, fx$mod_rec))
  joined <- merge(scored_fwd, scored_rev, by = "run_id")
  expect_equal(joined$score.x, joined$score.y, tolerance = 1e-8)
})

test_that("score_irt() respects the method argument", {
  fx <- irt_fixture_2pl()
  scored_eap <- suppressMessages(score_irt(fx$trials, fx$spec, fx$mod_rec))
  scored_ml  <- suppressMessages(score_irt(fx$trials, fx$spec, fx$mod_rec, method = "ML"))
  joined <- merge(scored_eap, scored_ml, by = "run_id")
  expect_false(isTRUE(all.equal(joined$score.x, joined$score.y)))
  gold <- scores(fx$mod_rec)
  joined_ml <- merge(scored_ml, gold, by = "run_id")
  joined_ml <- joined_ml[is.finite(joined_ml$score), ]
  expect_gt(cor(joined_ml$score, joined_ml$ability), 0.9)
})

test_that("score_irt() counts the items and responses that go into each score", {
  fx <- irt_fixture_2pl()
  # run1 missing two items and answering one the model doesn't have
  trials <- fx$trials |> dplyr::filter(!(run_id == "run1" & item_uid %in% c("item2", "item5")))
  trials <- rbind(trials, data.frame(run_id = "run1", dataset = "all", language = "en-US",
                                     item_uid = "not_in_model", correct = TRUE))
  scored <- suppressMessages(score_irt(trials, fx$spec, fx$mod_rec))
  expect_equal(scored$score_n_items[scored$run_id == "run1"], 4)
  expect_equal(scored$score_n_responses[scored$run_id == "run1"], 4)
  expect_true(all(scored$score_n_items[scored$run_id != "run1"] == 6))
  expect_true(all(scored$score_n_responses[scored$run_id != "run1"] == 6))
})

test_that("score_irt() counts a repeated item once in score_n_items, each time in score_n_responses", {
  skip_if_not_installed("mirt")
  set.seed(42)
  resp <- matrix(rbinom(600, 1, 0.6), ncol = 3, dimnames = list(NULL, c("a-1", "a-2", "b-1")))
  run_ids <- paste0("run", seq_len(nrow(resp)))
  mod_rec <- modelrecord(mirt::mirt(resp, 1, itemtype = "Rasch", verbose = FALSE), run_ids)
  spec <- list(item_task = "rep", language = "en-US", model_set = "test", subset = "all",
               itemtype = "Rasch", nfact = "f1", invariance = NA,
               redivis_source = "test:abcd:v1_0")
  trials <- data.frame(run_id = c("r1", "r1", "r1", "r2"), dataset = "all", language = "en-US",
                       item_uid = c("a", "b", "a", "a"), correct = c(TRUE, FALSE, TRUE, FALSE))
  scored <- suppressMessages(score_irt(trials, spec, mod_rec))
  expect_equal(scored$score_n_items, c(2, 1))
  expect_equal(scored$score_n_responses, c(3, 1))
})
