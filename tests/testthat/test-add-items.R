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
  ext <- add_items(fx$mod_rec, task_data, min_runs = 60)

  expect_identical(ext@group_names, c("g1", "g2", "g3", "(other)"))
  added <- ext@fit$added_groups
  expect_identical(added$group, c("g3", "(other)"))
  expect_identical(added$n_runs, c(800L, 70L))
  expect_lt(abs(added$mean[1] - -1), 4 * added$mean_se[1])
})

test_that("add_items_multigroup() fixes a small pooled group at the pooled prior", {
  fx <- irt_fixture_multigroup()
  task_data <- new_item_data(fx, c(n1 = 0), groups = c(g1 = 300, s1 = 20, s2 = 15),
                             means = c(g1 = 0, s1 = 0.5, s2 = 0.5), sds = c(g1 = 1, s1 = 1, s2 = 1))
  ext <- add_items(fx$mod_rec, task_data, min_runs = 100)

  expect_identical(ext@group_names, c("g1", "g2", "(other)"))
  expect_identical(nrow(ext@fit$added_groups), 0L)
  vals <- model_vals(fx$mod_rec)
  means <- vals$value[vals$item == "GROUP" & vals$name == "MEAN_1"]
  vars <- vals$value[vals$item == "GROUP" & vals$name == "COV_11"]
  other <- model_vals(ext)[model_vals(ext)$group == "(other)" & model_vals(ext)$item == "GROUP", ]
  expect_equal(other$value[other$name == "MEAN_1"], mean(means))
  expect_equal(other$value[other$name == "COV_11"], mean(vars) + mean((means - mean(means))^2))
})

test_that("add_items_multigroup() returns the model unchanged without estimable new items", {
  fx <- irt_fixture_multigroup()
  task_data <- new_item_data(fx, c(n1 = 0))
  task_data$data[[1]] <- task_data$data[[1]] |>
    dplyr::mutate(correct = dplyr::if_else(item_uid == "n1", TRUE, correct))
  expect_message(ext <- add_items(fx$mod_rec, task_data), "unchanged")

  expect_identical(items(ext), items(fx$mod_rec))
  expect_identical(model_vals(ext), model_vals(fx$mod_rec))
  expect_identical(ext@fit$no_var_items$item_uid, "n1")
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

test_that("add_items_multigroup() gives new items in a known slope class its slope", {
  skip_if_not_installed("mirt")
  set.seed(77)
  groups <- rep(c("g1", "g2"), each = 400)
  theta <- rnorm(length(groups), c(g1 = 0, g2 = 0.3)[groups])
  a <- c(0.7, 0.7, 1.6, 1.6, 1.6)
  b <- c(-1, 0, -0.5, 0.5, 1)
  resp <- matrix(rbinom(length(theta) * 5, 1, plogis(sweep(outer(theta, b, `-`), 2, a, `*`))),
                 ncol = 5, dimnames = list(NULL, paste0("c", 1:5, "-1")))
  # one slope per class: (c1, c2) and (c3, c4, c5)
  model <- mirt::mirt.model("F1 = 1-5\nCONSTRAIN = (1, 2, a1), (3, 4, 5, a1)")
  mod <- mirt::multipleGroup(resp, model, group = groups, itemtype = "2PL",
                             invariance = c("slopes", "intercepts", "free_means", "free_var"),
                             verbose = FALSE)
  rec <- modelrecord(mod, paste0("run", seq_along(groups)))
  rec@fit$slope_classes <- tibble::tibble(item_uid = paste0("c", 1:5), class = c("x", "x", "y", "y", "y"))
  rec_slopes <- mirt::coef(mod, simplify = TRUE)$g1$items[, "a1"]

  # new runs answering the anchors, a new item in class y and an unclassed one
  theta_new <- rnorm(600)
  new_resp <- matrix(rbinom(600 * 7, 1, plogis(sweep(outer(theta_new, c(b, 0, 0.3), `-`), 2, c(a, 1.6, 1), `*`))),
                     ncol = 7)
  trials <- irt_trials_from_matrix(new_resp, paste0("new", 1:600), c(paste0("c", 1:5), "c6", "z1"), 1:7, dataset = "g1")
  trials$chance <- 0
  task_data <- tidyr::nest(tibble::tibble(item_task = "t", trials), data = -"item_task")
  slope_classes_fn <- \(uids) c(c6 = "y", z1 = NA)[uids]
  ext <- add_items_multigroup(rec, task_data, task = "t", group = "dataset",
                              priors = list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3)),
                              slope_classes = slope_classes_fn)
  added <- ext@fit$added_items
  expect_identical(added$item_uid, c("c6", "z1"))
  # c6 takes class y's slope; z1 isn't classed, so its slope is estimated
  expect_equal(added$a1[1], unname(rec_slopes[3]))
  expect_false(isTRUE(all.equal(added$a1[2], unname(rec_slopes[3]))))
  expect_identical(ext@fit$slope_classes,
                   dplyr::bind_rows(rec@fit$slope_classes, tibble::tibble(item_uid = "c6", class = "y")))
  # without slope_classes, every new item has its own slope
  own <- add_items_multigroup(rec, task_data, task = "t", group = "dataset")
  expect_false(isTRUE(all.equal(own@fit$added_items$a1[1], unname(rec_slopes[3]))))
})

test_that("add_items_pooled() estimates new items in a single group model", {
  fx <- irt_fixture_2pl()
  set.seed(31)
  vals <- model_vals(fx$mod_rec)
  a <- vals$value[vals$name == "a1" & vals$item != "GROUP"]
  d <- vals$value[vals$name == "d"]
  theta <- rnorm(1500)
  new_d <- c(n1 = 0.5, n2 = -1)
  resp <- matrix(rbinom(1500 * 8, 1, plogis(sweep(outer(theta, rep(1, 8)), 2, c(a, 1, 1), `*`) +
                                              rep(c(d, new_d), each = 1500))), ncol = 8)
  trials <- irt_trials_from_matrix(resp, paste0("new", 1:1500), c(fx$item_uids, names(new_d)), 1:8, dataset = "x")
  trials$chance <- 0
  trials$language <- rep(c("en", "de"), length.out = nrow(trials))
  task_data <- tidyr::nest(tibble::tibble(item_task = "test", trials), data = -"item_task")
  ext <- add_items_pooled(fx$mod_rec, task_data, task = "test",
                          priors = list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3)))

  expect_identical(items(ext), c(items(fx$mod_rec), "n1-1", "n2-1"))
  base <- model_vals(fx$mod_rec)
  ext_vals <- model_vals(ext)
  expect_identical(ext_vals$value[match(paste(base$item, base$name), paste(ext_vals$item, ext_vals$name))],
                   base$value)
  added <- ext@fit$added_items
  expect_identical(added$item_uid, names(new_d))
  expect_true(all(abs(added$d - new_d) < 4 * added$difficulty_se * added$a1))
  # subsetting
  sub <- add_items_pooled(fx$mod_rec, task_data, task = "test", subset_var = "language", subset_val = "en")
  expect_identical(sub@fit$added_items$n_responses, rep(750L, 2))
})
