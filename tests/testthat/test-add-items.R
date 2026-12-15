# Tests for add_items_multigroup(), which estimates new items' parameters in a
# scalar multigroup model with every existing item and group parameter fixed.

# nested task data of runs answering the multigroup fixture's items and new
# items with known difficulties (Rasch, intercept d = -difficulty)
new_item_data <- \(fx, new_d, groups = c(g1 = 300), means = c(g1 = 0), sds = c(g1 = 1),
                   anchors = TRUE, seed = 21) {
  set.seed(seed)
  vals <- model_vals(fx$mod_rec)
  d_model <- vals$value[vals$group == "g1" & vals$name == "d"]
  d <- c(if (anchors) d_model, new_d)
  item_uids <- c(if (anchors) paste0("m", seq_along(d_model)), names(new_d))
  run_groups <- rep(names(groups), times = groups)
  theta <- rnorm(length(run_groups), means[run_groups], sds[run_groups])
  resp <- matrix(rbinom(length(run_groups) * length(d), 1, plogis(outer(theta, d, `+`))),
                 nrow = length(run_groups))
  run_ids <- paste0("new_run", seq_along(run_groups))
  trials <- irt_trials_from_matrix(resp, run_ids, item_uids, seq_along(d), dataset = run_groups)
  trials$chance <- 0
  tidyr::nest(tibble::tibble(item_task = "mg", trials), data = -"item_task")
}

add_items <- \(mod_rec, task_data, ...) {
  add_items_multigroup(mod_rec, task_data, task = "mg", group = "dataset", ...)
}

test_that("add_items_multigroup() leaves the model's items, groups and scores unchanged", {
  fx <- irt_fixture_multigroup()
  ext <- add_items(fx$mod_rec, new_item_data(fx, c(n1 = 0.5, n2 = -1)))

  expect_identical(ext@group_names, c("g1", "g2"))
  expect_identical(items(ext), c(items(fx$mod_rec), "n1-1", "n2-1"))
  base_vals <- model_vals(fx$mod_rec)
  ext_vals <- model_vals(ext)
  key <- \(v) paste(v$group, v$item, v$name)
  expect_identical(ext_vals$value[match(key(base_vals), key(ext_vals))], base_vals$value)
  # the calibration runs come first, with their responses to the model's items
  expect_identical(ext@runs[seq_along(fx$run_ids)], fx$run_ids)
  expect_equal(unname(ext@data[seq_along(fx$run_ids), items(fx$mod_rec)]), unname(fx$mod_rec@data))
})

test_that("add_items_multigroup() recovers new items' difficulties with standard errors", {
  fx <- irt_fixture_multigroup()
  new_d <- c(n1 = 0.8, n2 = -0.3, n3 = -1.5)
  ext <- add_items(fx$mod_rec, new_item_data(fx, new_d, groups = c(g1 = 1500)))
  added <- ext@fit$added_items

  expect_identical(added$item_uid, names(new_d))
  expect_equal(added$a1, rep(1, 3))
  expect_equal(added$difficulty, -added$d)
  expect_true(all(added$difficulty_se > 0 & added$difficulty_se < 0.2))
  expect_true(all(abs(added$difficulty - -new_d) < 4 * added$difficulty_se))
  expect_identical(added$n_responses, rep(1500L, 3))
  # equal across groups (scalar)
  ext_vals <- model_vals(ext)
  d_n1 <- ext_vals$value[ext_vals$item == "n1-1" & ext_vals$name == "d"]
  expect_equal(d_n1[1], d_n1[2])
})

test_that("add_items_multigroup()'s standard errors match mirt's", {
  fx <- irt_fixture_multigroup()
  task_data <- new_item_data(fx, c(n1 = 0.4), groups = c(g1 = 600))
  ext <- add_items(fx$mod_rec, task_data)

  # single group model of the new runs, with the model's items fixed and g1's
  # distribution
  trials <- task_data$data[[1]]
  resp <- tidyr::pivot_wider(trials[c("run_id", "item_uid", "correct")],
                             names_from = "item_uid", values_from = "correct")
  resp <- as.matrix(resp[-1]) * 1
  colnames(resp) <- c(items(fx$mod_rec), "n1-1")
  pars <- mirt::mirt(resp, 1, itemtype = "Rasch", pars = "values")
  g1 <- group_vals(fx$mod_rec, "g1")
  fixed <- paste(pars$item, pars$name) %in% paste(g1$item, g1$name)
  pars$value[fixed] <- g1$value[match(paste(pars$item, pars$name)[fixed], paste(g1$item, g1$name))]
  pars$est <- pars$item == "n1-1" & pars$name == "d"
  alone <- mirt::mirt(resp, pars = pars, SE = TRUE, verbose = FALSE)
  alone_d <- mirt::coef(alone, printSE = TRUE)[["n1-1"]]

  # the calibration runs didn't answer n1, so they don't inform it
  expect_equal(ext@fit$added_items$d, alone_d["par", "d"], tolerance = 1e-3)
  expect_equal(ext@fit$added_items$difficulty_se, alone_d["SE", "d"], tolerance = 0.02)
})

test_that("add_items_multigroup() estimates new groups, pooling small ones", {
  fx <- irt_fixture_multigroup()
  task_data <- new_item_data(fx, c(n1 = 0),
                             groups = c(g3 = 800, s1 = 40, s2 = 30),
                             means = c(g3 = -1, s1 = 0.5, s2 = 0.5), sds = c(g3 = 0.8, s1 = 1, s2 = 1))
  ext <- add_items(fx$mod_rec, task_data, min_runs = 100)

  expect_identical(ext@group_names, c("g1", "g2", "g3", "(other)"))
  added <- ext@fit$added_groups
  expect_identical(added$group, c("g3", "(other)"))
  expect_identical(added$n_runs, c(800L, 70L))
  expect_lt(abs(added$mean[1] - -1), 4 * added$mean_se[1])
})

test_that("add_items_multigroup() tabulates items with one response value", {
  fx <- irt_fixture_multigroup()
  task_data <- new_item_data(fx, c(n1 = 0))
  extra <- task_data$data[[1]] |> dplyr::filter(item_uid == "n1")
  task_data$data[[1]] <- dplyr::bind_rows(
    task_data$data[[1]],
    dplyr::mutate(extra, item_uid = "all_right", correct = TRUE),
    dplyr::mutate(extra[1:7, ], item_uid = "all_wrong", correct = FALSE))
  ext <- add_items(fx$mod_rec, task_data)

  expect_identical(ext@fit$added_items$item_uid, "n1")
  no_var <- ext@fit$no_var_items
  expect_identical(no_var$item_uid, c("all_right", "all_wrong"))
  expect_identical(no_var$n_responses, c(300L, 7L))
  expect_identical(no_var$value, c(1, 0))
  expect_false(any(c("all_right-1", "all_wrong-1") %in% items(ext)))
})

test_that("add_items_multigroup() adds responses of calibration runs to new items", {
  fx <- irt_fixture_multigroup()
  # the calibration runs' own responses, plus a new item
  set.seed(5)
  trials <- fx$trials
  new <- trials[trials$item_uid == "m1", ]
  new$item_uid <- "n1"
  new$correct <- as.logical(rbinom(nrow(new), 1, 0.5))
  trials <- rbind(trials, new)
  trials$chance <- 0
  task_data <- tidyr::nest(tibble::tibble(item_task = "mg", trials), data = -"item_task")
  ext <- add_items(fx$mod_rec, task_data)

  expect_identical(ext@runs, fx$run_ids)
  expect_identical(ext@group_names, c("g1", "g2"))
  expect_equal(unname(ext@data[, "n1-1"]), as.numeric(new$correct))
})
