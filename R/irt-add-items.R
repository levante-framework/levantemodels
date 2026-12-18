#' Add new items to a scalar multigroup model
#'
#' Estimates parameters for items in `task_data` that aren't in `mod_rec`,
#' with every parameter of the model's items and groups held fixed at its
#' value in `mod_rec` (fixed item parameter calibration), and returns a
#' [ModelRecord] of the model with the new items added. The scale is that of
#' `mod_rec`, so the existing items' parameters and the existing runs' scores
#' don't change. Nothing is written to disk.
#'
#' The new items are estimated from every run that answered them: runs in the
#' record's calibration data keep their calibration responses, with their
#' responses to the new items added, and other runs are added with their
#' responses to both the model's items and the new items. The model's items
#' anchor the new items on the scale. A run in a group of `mod_rec` has that
#' group's fixed latent distribution. Runs in other groups are added as new
#' groups whose latent means and variances are estimated together with the
#' new items: one group per value of `group` with at least `min_runs` runs,
#' and the smaller ones pooled into one group, `"(other)"`. If `"(other)"`
#' has fewer than `min_runs` runs too, its distribution is fixed at the mean
#' and variance of the pooled prior of the model's original groups (the
#' equal-weight mixture of their distributions; see [pooled_group_model()]),
#' and it isn't listed in `added_groups`.
#'
#' New items are parameterized as the model's items are: a Rasch model's new
#' items get a difficulty, a 2PL model's a difficulty and a slope, and a
#' model with slope classes (`mod_rec@fit$slope_classes`) gives a new item in
#' a known class that class's slope (fixed) and a new item in no known class
#' its own. The new items' classes come from `slope_classes`. Every new item's lower asymptote is fixed at its `chance`. Its
#' instances (repeated presentations, numbered by [dedupe_items()]) share its
#' parameters, which are equal across groups (scalar invariance). `priors`
#' apply to the new items' parameters, as in [fit_task_models_multigroup()].
#'
#' Items whose responses all have the same value (all correct or all
#' incorrect) can't be estimated and break the model, so they are left out
#' and tabulated in `mod_rec@fit$no_var_items` instead, for difficulties set
#' by hand. Instances of an estimated item with no variance of their own are
#' left out too, as in fitting. Responses to instances of the model's items
#' that the model doesn't have (e.g. a third presentation where it has two)
#' are dropped. This assumes scalar invariance holds for the new items and
#' does not test it.
#'
#' @inheritParams add_groups_multigroup
#' @inheritParams fit_task_models_multigroup
#' @param task_data nested task data with a `chance` column in `data` (the
#'   new items' lower asymptotes)
#' @param min_runs minimum number of runs for a new group of its own; groups
#'   with fewer runs are pooled into `"(other)"`
#' @param slope_classes for a model with slope classes, a function taking a
#'   vector of item UIDs and returning each one's slope class (e.g.
#'   [sds_slope_classes()]); `NULL` (default) gives every new item its own
#'   slope
#' @returns ModelRecord object. Its `fit` list has `added_items` (each new
#'   item's parameters, difficulty with its standard error (with a normal
#'   prior on `d`, the posterior standard deviation), and numbers of
#'   instances, responses and runs), `added_groups` (accumulated as in
#'   [add_groups_multigroup()]) and `no_var_items` (each item left out for
#'   having one response value: its numbers of responses and runs, and that
#'   value, 0 or 1). If no new item has more than one response value,
#'   `mod_rec` is returned with only `no_var_items` added.
#' @export
add_items_multigroup <- \(mod_rec, task_data, task, group, priors = NULL, min_runs = 100,
                          slope_classes = NULL) {

  group_name <- rlang::as_name(rlang::enquo(group))

  stopifnot("mod_rec must be a scalar multigroup model" =
              model_class(mod_rec) == "MultipleGroupClass" &&
              setequal(mod_rec@invariance, invariances$scalar))

  trials <- task_data |>
    filter(.data$item_task == task) |>
    tidyr::unnest("data") |>
    rename(group = all_of(group_name)) |>
    mutate(item_uid = as.character(.data$item_uid)) |>
    filter(!is.na(.data$correct))
  prep <- add_items_data(mod_rec, trials)
  if (is.null(prep$new_trials)) return(prep$mod_rec)
  no_var_items <- prep$no_var_items
  new_trials <- prep$new_trials
  new_insts <- prep$new_insts
  new_uids <- prep$new_uids
  model_insts <- prep$model_insts
  model_uids <- prep$model_uids
  calib <- prep$calib
  other <- prep$other
  run_groups <- prep$trials |> distinct(.data$run_id, .data$group)
  stopifnot("each run must be in one group" = !anyDuplicated(run_groups$run_id))
  other_groups <- run_groups$group[match(rownames(other), run_groups$run_id)]

  # groups for the other runs: the model's, or new ones
  new_labels <- setdiff(unique(other_groups), mod_rec@group_names)
  n_new_runs <- table(other_groups[other_groups %in% new_labels])
  small <- names(n_new_runs)[n_new_runs < min_runs]
  other_groups[other_groups %in% small] <- "(other)"
  new_groups <- c(sort(setdiff(new_labels, small)), if (length(small) > 0) "(other)")
  stopifnot("a new group has the name of a group of the model" = !any(new_groups %in% mod_rec@group_names))
  group_levels <- c(mod_rec@group_names, new_groups)

  data_all <- rbind(calib, other)
  groups_all <- factor(c(mod_rec@groups, other_groups), levels = group_levels)

  # parameter table of the extended model
  base_vals <- model_vals(mod_rec)
  itemtype <- mod_rec@itemtype
  spec <- add_items_spec(mod_rec, new_trials, new_insts, data_all, priors)
  guess <- spec$guess
  # the new items' parameters are equal across groups (scalar). Item names in
  # mirt's invariance constrain only those items; the model's invariance
  # would also free the existing groups' means and variances
  vals <- mirt::multipleGroup(
    data = data_all,
    itemtype = itemtype,
    model = spec$model,
    group = groups_all,
    invariance = new_insts,
    pars = "values",
    guess = guess
  )

  # fix every parameter of the model's items and groups
  key <- paste(base_vals$group, base_vals$item, base_vals$name)
  vals_key <- paste(vals$group, vals$item, vals$name)
  fixed <- vals_key %in% key
  vals$value[fixed] <- base_vals$value[match(vals_key[fixed], key)]
  vals$est[fixed] <- FALSE
  vals$const[fixed] <- "none"
  stopifnot("the extended model is missing parameters of the model" = all(key %in% vals_key))
  # in new groups, the model's items take the first group's values (equal
  # across groups under scalar invariance), fixed
  first_vals <- base_vals[base_vals$group == mod_rec@group_names[[1]] & base_vals$item != "GROUP", ]
  first_key <- paste(first_vals$item, first_vals$name)
  in_new <- vals$group %in% new_groups & vals$item %in% model_insts
  vals$value[in_new] <- first_vals$value[match(paste(vals$item, vals$name)[in_new], first_key)]
  vals$est[in_new] <- FALSE
  vals$const[in_new] <- "none"
  stopifnot("a new group is missing values of the model's items" = !anyNA(vals$value[in_new]))
  # new groups: free mean and variance, except a pooled group of fewer than
  # min_runs runs, which takes the moments of the pooled prior of the model's
  # original groups (an equal-weight mixture; added groups don't enter it)
  new_group_dist <- vals$group %in% new_groups & vals$name %in% c("MEAN_1", "COV_11")
  vals$est[new_group_dist] <- TRUE
  fixed_other <- "(other)" %in% new_groups && sum(other_groups == "(other)") < min_runs
  if (fixed_other) {
    original <- setdiff(mod_rec@group_names, mod_rec@fit$added_groups$group)
    gp <- base_vals[base_vals$item == "GROUP" & base_vals$group %in% original, ]
    means <- gp$value[gp$name == "MEAN_1"]
    vars <- gp$value[gp$name == "COV_11"]
    pooled <- c(MEAN_1 = mean(means), COV_11 = mean(vars) + mean((means - mean(means))^2))
    in_other <- vals$group == "(other)" & vals$name %in% names(pooled)
    vals$value[in_other] <- pooled[vals$name[in_other]]
    vals$est[in_other] <- FALSE
  }
  # new items in a known slope class get its slope, fixed: the classes of the
  # model's items are in the record, and the new items' come from
  # slope_classes
  classes <- mod_rec@fit$slope_classes
  if (!is.null(classes) && is.function(slope_classes)) {
    new_class <- as.character(slope_classes(new_uids))
    stopifnot("slope_classes must return one class per item" = length(new_class) == length(new_uids))
    classes <- bind_rows(classes, tibble::tibble(item_uid = new_uids, class = new_class) |>
                           filter(!is.na(.data$class), !.data$item_uid %in% classes$item_uid))
  }
  classed_new <- character()
  if (!is.null(classes) && itemtype != "Rasch") {
    # (slope_class, since mirt's parameter table has its own `class`)
    class_slopes <- base_vals |>
      filter(.data$name == "a1", .data$group == mod_rec@group_names[[1]]) |>
      mutate(item_uid = stringr::str_remove(.data$item, "-\\d+$")) |>
      inner_join(classes |> select("item_uid", slope_class = "class"), by = "item_uid") |>
      distinct(.data$slope_class, slope = .data$value)
    stopifnot("a slope class has more than one slope" = !anyDuplicated(class_slopes$slope_class))
    new_slope <- vals$name == "a1" & vals$item %in% new_insts
    item_class <- classes$class[match(stringr::str_remove(vals$item, "-\\d+$"), classes$item_uid)]
    class_slope <- class_slopes$slope[match(item_class, class_slopes$slope_class)]
    fix_slope <- new_slope & !is.na(class_slope)
    vals$value[fix_slope] <- class_slope[fix_slope]
    vals$est[fix_slope] <- FALSE
    vals$const[fix_slope] <- "none"
    classed_new <- unique(stringr::str_remove(vals$item[fix_slope], "-\\d+$"))
  }

  mod <- mirt::multipleGroup(
    data = data_all,
    itemtype = itemtype,
    group = groups_all,
    invariance = new_insts,
    pars = vals,
    guess = guess,
    verbose = FALSE,
    technical = list(NCYCLES = 5000)
  )

  # check that the fixed parameters didn't move (the record keeps the
  # original values)
  fitted_vals <- mirt::mod2values(mod)
  fitted_key <- paste(fitted_vals$group, fitted_vals$item, fitted_vals$name)
  stopifnot(isTRUE(all.equal(fitted_vals$value[match(key, fitted_key)], base_vals$value, tolerance = 1e-10)))
  ext_vals <- fitted_vals
  ext_vals$value[match(key, fitted_key)] <- base_vals$value

  ext_rec <- modelrecord(mod, rownames(data_all))
  ext_rec@model_vals <- as.data.frame(ext_vals)
  ext_rec@invariance <- mod_rec@invariance
  # the new items' classes join the record's, if their class has a slope
  ext_rec@fit$slope_classes <- if (!is.null(classes)) {
    classes |> filter(.data$item_uid %in% c(model_uids, classed_new))
  }

  added_items <- added_items_table(mod, new_trials, new_insts, priors)

  added_groups <- purrr::map(setdiff(new_groups, if (fixed_other) "(other)"), \(g) {
    gp <- mirt::coef(mod)[[g]]$GroupPars
    se <- group_dist_se(mod, g, gp[1, "MEAN_1"], gp[1, "COV_11"])
    tibble::tibble(group = g, n_runs = sum(other_groups == g),
                   n_items = sum(colSums(!is.na(other[other_groups == g, , drop = FALSE])) > 0),
                   mean = gp[1, "MEAN_1"], mean_se = se[[1]],
                   var = gp[1, "COV_11"], var_se = se[[2]])
  }) |> purrr::list_rbind()

  ext_rec@fit$added_items <- bind_rows(mod_rec@fit$added_items, added_items)
  ext_rec@fit$added_groups <- bind_rows(mod_rec@fit$added_groups, added_groups)
  ext_rec@fit$no_var_items <- bind_rows(mod_rec@fit$no_var_items, no_var_items)
  ext_rec
}

#' Add new items to a single group model
#'
#' The counterpart of [add_items_multigroup()] for a single group model, such
#' as a by-language model: estimates parameters for items in `task_data` that
#' aren't in `mod_rec`, with every parameter of the model's items and its
#' latent distribution held fixed, and returns a [ModelRecord] of the model
#' with the new items added. Every run that answered a new item is under the
#' model's latent distribution. Data preparation, the new items'
#' parameterization, items with one response value and the returned `fit`
#' entries (without `added_groups`) are as in [add_items_multigroup()].
#'
#' @inheritParams add_items_multigroup
#' @param subset_var,subset_val variable (a column of `task_data` or the
#'   nested `data`) and value to subset `task_data` to, e.g. `"language"` and
#'   the model's language; `NULL` (default) uses all of it
#' @returns ModelRecord object
#' @export
add_items_pooled <- \(mod_rec, task_data, task, priors = NULL, subset_var = NULL, subset_val = NULL) {

  stopifnot("mod_rec must be a single group model" = model_class(mod_rec) == "SingleGroupClass")

  trials <- task_data |>
    filter(.data$item_task == task) |>
    tidyr::unnest("data") |>
    mutate(item_uid = as.character(.data$item_uid)) |>
    filter(!is.na(.data$correct))
  if (!is.null(subset_var)) trials <- trials |> filter(.data[[subset_var]] == subset_val)

  prep <- add_items_data(mod_rec, trials)
  if (is.null(prep$new_trials)) return(prep$mod_rec)
  data_all <- rbind(prep$calib, prep$other)

  base_vals <- model_vals(mod_rec)
  spec <- add_items_spec(mod_rec, prep$new_trials, prep$new_insts, data_all, priors)
  vals <- mirt::mirt(data = data_all, model = spec$model, itemtype = mod_rec@itemtype,
                     pars = "values", guess = spec$guess)

  # fix every parameter of the model's items and its latent distribution
  key <- paste(base_vals$item, base_vals$name)
  vals_key <- paste(vals$item, vals$name)
  stopifnot("the extended model is missing parameters of the model" = all(key %in% vals_key))
  fixed <- vals_key %in% key
  vals$value[fixed] <- base_vals$value[match(vals_key[fixed], key)]
  vals$est[fixed] <- FALSE
  vals$const[fixed] <- "none"

  mod <- mirt::mirt(data = data_all, itemtype = mod_rec@itemtype, pars = vals, guess = spec$guess,
                    verbose = FALSE, technical = list(NCYCLES = 5000))

  # check that the fixed parameters didn't move (the record keeps the
  # original values)
  fitted_vals <- mirt::mod2values(mod)
  fitted_key <- paste(fitted_vals$item, fitted_vals$name)
  stopifnot(isTRUE(all.equal(fitted_vals$value[match(key, fitted_key)], base_vals$value, tolerance = 1e-10)))
  fitted_vals$value[match(key, fitted_key)] <- base_vals$value

  ext_rec <- modelrecord(mod, rownames(data_all))
  ext_rec@model_vals <- as.data.frame(fitted_vals)
  ext_rec@invariance <- mod_rec@invariance
  ext_rec@fit$added_items <- bind_rows(mod_rec@fit$added_items,
                                       added_items_table(mod, prep$new_trials, prep$new_insts, priors))
  ext_rec@fit$no_var_items <- bind_rows(mod_rec@fit$no_var_items, prep$no_var_items)
  ext_rec
}

# the data for adding items to a model: trials prepared as for fitting, the
# new items with one response value tabulated and left out, and response
# matrices over the model's and the new items' instances for the calibration
# runs (their calibration responses plus the new items) and for other runs
# that answered a new item. Without estimable new items, returns the record
# with the tabulation added, as `mod_rec`, and no `new_trials`.
add_items_data <- \(mod_rec, trials) {
  stopifnot("task_data needs a chance column" = "chance" %in% names(trials))
  trials <- trials |> dedupe_items() |> mutate(item_inst = as.character(.data$item_inst))

  # the model's items, and the new ones
  model_insts <- items(mod_rec)
  model_uids <- unique(stringr::str_remove(model_insts, "-\\d+$"))
  is_new <- !trials$item_uid %in% model_uids
  extra <- !is_new & !trials$item_inst %in% model_insts
  if (any(extra)) message(glue::glue("Dropping {sum(extra)} responses to instances the model doesn't have"))
  trials <- trials[!extra, ]
  is_new <- !trials$item_uid %in% model_uids

  # new items with one response value can't be estimated: tabulate them
  new_trials <- trials[is_new, ]
  no_var_items <- new_trials |>
    summarise(n_responses = n(), n_runs = n_distinct(.data$run_id),
              n_values = n_distinct(.data$correct), value = as.numeric(first(.data$correct)),
              .by = "item_uid") |>
    filter(.data$n_values == 1) |>
    select("item_uid", "n_responses", "n_runs", "value") |>
    arrange(.data$item_uid)
  new_trials <- new_trials |>
    filter(!.data$item_uid %in% no_var_items$item_uid) |>
    remove_no_var_items()
  if (nrow(new_trials) == 0) {
    message("No new items with more than one response value; returning the model unchanged")
    mod_rec@fit$no_var_items <- bind_rows(mod_rec@fit$no_var_items, no_var_items)
    return(list(mod_rec = mod_rec))
  }
  new_insts <- unique(new_trials$item_inst)

  # responses to the model's items and the new items, by run
  trials <- bind_rows(trials[!is_new, ], new_trials)
  resp_new <- trials |>
    mutate(correct = as.numeric(.data$correct)) |>
    select("run_id", "item_inst", "correct") |>
    tidyr::pivot_wider(names_from = "item_inst", values_from = "correct") |>
    tibble::column_to_rownames("run_id") |>
    as.matrix()
  all_insts <- c(model_insts, new_insts)
  widen <- \(m, rows) {
    out <- matrix(NA_real_, length(rows), length(all_insts), dimnames = list(rows, all_insts))
    keep_rows <- intersect(rows, rownames(m))
    keep_cols <- intersect(all_insts, colnames(m))
    out[keep_rows, keep_cols] <- m[keep_rows, keep_cols]
    out
  }

  # calibration runs keep their calibration responses, plus the new items
  calib <- widen(mod_rec@data |> `rownames<-`(mod_rec@runs), mod_rec@runs)
  in_calib <- intersect(mod_rec@runs, rownames(resp_new))
  calib[in_calib, new_insts] <- resp_new[in_calib, new_insts]

  # other runs with responses to the new items
  other <- widen(resp_new, setdiff(rownames(resp_new), mod_rec@runs))
  other <- other[rowSums(!is.na(other[, new_insts, drop = FALSE])) > 0, , drop = FALSE]

  list(trials = trials, no_var_items = no_var_items, new_trials = new_trials,
       new_insts = new_insts, new_uids = unique(new_trials$item_uid),
       model_insts = model_insts, model_uids = model_uids, calib = calib, other = other)
}

# lower asymptotes of the model's items (from the record) and the new items
# (their chance), and the model string of the extended model: instance
# constraints, dimension and priors (every item has two categories)
add_items_spec <- \(mod_rec, new_trials, new_insts, data_all, priors) {
  base_vals <- model_vals(mod_rec)
  model_insts <- items(mod_rec)
  chance_new <- new_trials |> distinct(.data$item_inst, .data$chance)
  stopifnot("each new item instance needs one chance" = !anyDuplicated(chance_new$item_inst))
  g_model <- base_vals |>
    filter(.data$group == base_vals$group[[1]], .data$name == "g") |>
    select("item", "value")
  guess <- c(g_model$value[match(model_insts, g_model$item)],
             chance_new$chance[match(new_insts, chance_new$item_inst)])
  stopifnot("every item needs a lower asymptote" = !anyNA(guess))
  all_insts <- c(model_insts, new_insts)
  str_df <- tibble::tibble(item_inst = all_insts,
                           item_uid = stringr::str_remove(all_insts, "-\\d+$"),
                           chance = guess) |>
    tidyr::crossing(correct = c(0, 1))
  list(guess = guess,
       model = mirt::mirt.model(generate_model_str_numeric(str_df, data_all, mod_rec@itemtype, mod_rec@nfact, priors)))
}

# the new items' parameters (the first group's, equal across groups), their
# difficulties with standard errors, and their numbers of instances,
# responses and runs
added_items_table <- \(mod, new_trials, new_insts, priors) {
  coefs <- mirt::coef(mod, simplify = TRUE)
  items <- if (is(mod, "MultipleGroupClass")) coefs[[1]]$items else coefs$items
  counts <- new_trials |>
    summarise(n_inst = n_distinct(.data$item_inst), n_responses = n(), n_runs = n_distinct(.data$run_id),
              .by = "item_uid")
  added <- tibble::tibble(item_inst = rownames(items), a1 = unname(items[, "a1"]),
                          d = unname(items[, "d"]), g = unname(items[, "g"])) |>
    filter(.data$item_inst %in% new_insts) |>
    mutate(item_uid = stringr::str_remove(.data$item_inst, "-\\d+$")) |>
    distinct(.data$item_uid, .data$a1, .data$d, .data$g) |>
    mutate(difficulty = -.data$d / .data$a1) |>
    left_join(item_difficulty_se(mod, new_insts, d_prior_sd = normal_prior_sd(priors$d)), by = "item_uid") |>
    left_join(counts, by = "item_uid") |>
    select("item_uid", "a1", "d", "g", "difficulty", "difficulty_se", "n_inst", "n_responses", "n_runs")
  stopifnot("an item's instances have different parameters" = !anyDuplicated(added$item_uid))
  added
}

# standard deviation of a normal prior given as c("norm", mean, sd), or NULL
normal_prior_sd <- \(prior) {
  if (length(prior) == 3 && prior[[1]] == "norm") as.numeric(prior[[3]])
}

# standard error of each new item's difficulty, with every other parameter at
# its estimate: from the observed information of the item's intercept in the
# marginal log-likelihood of the runs that answered it (each run's latent
# distribution is its group's), by quadrature over theta, plus the
# information of a normal prior on the intercept (d_prior_sd), so that it is
# a posterior standard deviation; divided by the slope. An item's instances
# share its intercept.
item_difficulty_se <- \(mod, insts, d_prior_sd = NULL, theta = seq(-8, 8, length.out = 201)) {
  multigroup <- is(mod, "MultipleGroupClass")
  group_names <- if (multigroup) mirt::extract.mirt(mod, "groupNames") else "all"
  groups <- if (multigroup) mirt::extract.mirt(mod, "group") else rep("all", nrow(mirt::extract.mirt(mod, "data")))
  data <- mirt::extract.mirt(mod, "data")
  uids <- stringr::str_remove(insts, "-\\d+$")
  # per group: log-likelihood of each run's responses at each theta, and the
  # group's latent density
  by_group <- purrr::map(group_names, \(gn) {
    gm <- if (multigroup) mirt::extract.group(mod, gn) else mod
    rows <- which(groups == gn)
    resp <- data[rows, , drop = FALSE]
    ll <- matrix(0, length(rows), length(theta))
    for (j in seq_len(ncol(resp))) {
      p <- mirt::probtrace(mirt::extract.item(gm, j), matrix(theta))[, 2]
      x <- resp[, j]
      ok <- !is.na(x)
      ll[ok, ] <- ll[ok, ] + outer(x[ok], log(p)) + outer(1 - x[ok], log(1 - p))
    }
    gp <- mirt::coef(gm)$GroupPars
    w <- stats::dnorm(theta, gp[1, "MEAN_1"], sqrt(gp[1, "COV_11"]))
    list(rows = rows, ll = ll, w = w / sum(w), gm = gm)
  })
  purrr::map(unique(uids), \(uid) {
    cols <- which(colnames(data) %in% insts[uids == uid])
    # the item's d and slope (first instance; instances are constrained equal)
    pars <- mirt::coef(by_group[[1]]$gm)[[cols[1]]]
    a <- pars[1, "a1"]
    d <- pars[1, "d"]
    g <- pars[1, "g"]
    # marginal log-likelihood of the runs answering the item, as a function of d
    loglik <- \(dd) {
      sum(purrr::map_dbl(by_group, \(bg) {
        resp <- data[bg$rows, cols, drop = FALSE]
        answered <- rowSums(!is.na(resp)) > 0
        if (!any(answered)) return(0)
        ll <- bg$ll[answered, , drop = FALSE]
        r <- resp[answered, , drop = FALSE]
        p_old <- g + (1 - g) * stats::plogis(a * theta + d)
        p_new <- g + (1 - g) * stats::plogis(a * theta + dd)
        n1 <- rowSums(r == 1, na.rm = TRUE)
        n0 <- rowSums(r == 0, na.rm = TRUE)
        ll <- ll + outer(n1, log(p_new) - log(p_old)) + outer(n0, log(1 - p_new) - log(1 - p_old))
        m <- apply(ll, 1, max)
        sum(m + log(exp(ll - m) %*% bg$w))
      }))
    }
    info <- -stats::optimHess(d, loglik)[1, 1] + if (is.null(d_prior_sd)) 0 else 1 / d_prior_sd^2
    tibble::tibble(item_uid = uid, difficulty_se = sqrt(1 / info) / a)
  }) |> purrr::list_rbind()
}
