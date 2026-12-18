#' Given trial data and model record, score data from corresponding model
#'
#' @param trial_data_task trial data from one task and one dataset
#' @param mod_spec list with entries item_task, language, model_set, subset, itemtype, nfact, invariance
#' @param mod_rec ModelRecord object
#' @param method fscores estimation method, e.g. "EAP" (default) or "ML"; see mirt::fscores()
#' @return tibble with scores, one row per run: `run_id`, `score`, `score_se`,
#'   `score_n_items` (number of distinct items the run responded to among the
#'   model's items), `score_n_responses` (number of responses to the model's
#'   items, counting repeats of an item), `score_type`, `scoring_model`,
#'   `registry_version`
#' @export
score_irt <- \(trial_data_task, mod_spec, mod_rec, method = "EAP") {
  message(glue::glue('--Using IRT scoring'))

  # prep new data for model
  data_filtered <- trial_data_task |> rename(group = "dataset") |> dedupe_items()
  data_wide <- data_filtered |> to_mirt_shape_grouped()
  data_prepped <- data_wide |> select(-"group")
  groups <- data_wide |> pull("group")
  data_group <- unique(groups)
  stopifnot("trial data must be from one dataset" = length(data_group) == 1)

  # handle data having groups that aren't in model
  new_group <- FALSE
  if (any(!(data_group %in% mod_rec@group_names))) {
    # for metric or configural models, scoring not possible
    if (!is.na(mod_spec$invariance) & mod_spec$invariance %in% c("metric", "configural")) {
      message(glue::glue("For scoring with {mod_spec$invariance} models, all groups in data must be in specified model."))
      return()
      # for scalar models, item parameters are shared across groups, but each
      # group has its own mean and variance, so score under the pooled
      # distribution of the model's groups
    } else if (!is.na(mod_spec$invariance) & mod_spec$invariance == "scalar") {
      new_group <- TRUE
      # for multigroup models with unspecified invariance, scoring not possible
    } else if (model_class(mod_rec) == "MultipleGroupClass") {
      stop(glue::glue("Can't score group {data_group}, which is not in the multigroup model and the model's invariance is not specified."))
    }
  }

  # subset data to items present in model
  overlap_items <- intersect(colnames(data_prepped), items(mod_rec))
  if (length(overlap_items) == 0) {
    message("Can't score task data from given model record (no overlapping items)")
    stop("invalid_scoring_model")
  }
  data_aligned <- data_prepped |> select(!!overlap_items)
  # add columns with NA values for items present in model but not in data
  missing_items <- setdiff(items(mod_rec), colnames(data_prepped))
  data_aligned[,missing_items] <- NA

  # reorder columns to the model's item order: mirt::fscores() matches the
  # columns of response.pattern to the model's items by position, not by name,
  # so a mismatched column order silently scores each response against the
  # wrong items
  data_aligned <- data_aligned[, items(mod_rec)]
  stopifnot(identical(colnames(data_aligned), items(mod_rec)))

  # what goes into each run's score: responses to the model's items, and the
  # distinct items they are to (repeats of an item are separate model items,
  # item_uid-1, item_uid-2, ..., but count as one item here)
  answered <- !is.na(as.matrix(data_aligned))
  inst_uids <- data_filtered |> distinct(.data$item_inst, .data$item_uid)
  col_uids <- inst_uids$item_uid[match(colnames(answered), inst_uids$item_inst)]
  n_responses <- rowSums(answered)
  in_data <- !is.na(col_uids) # model items absent from the data have no responses
  n_items <- colSums(rowsum(t(answered[, in_data, drop = FALSE]) * 1L, col_uids[in_data]) > 0)

  # set up mirt model object for data using parameter values from model record
  if (model_class(mod_rec) == "SingleGroupClass") {
    # reconstruct single group model
    mod <- model_from_record(mod_rec)
  } else if (model_class(mod_rec) == "MultipleGroupClass" && new_group) {
    # data's group not in model: score under the pooled distribution of the model's groups
    mod <- pooled_group_model(mod_rec)
  } else if (model_class(mod_rec) == "MultipleGroupClass") {
    # single group model for the data's group
    mod <- mirt::mirt(data = mod_rec@data, pars = group_vals(mod_rec, data_group), TOL = NaN)
  }

  # get scores from model
  scores <- mirt::fscores(mod, method = method, response.pattern = data_aligned,
                          full.scores.SE = TRUE)

  # return scores tibble with better names and run_ids added back in
  scores |>
    as_tibble() |>
    mutate(across(everything(), as.numeric)) |>
    rename(score = "F1", score_se = "SE_F1") |>
    mutate(run_id = rownames(data_prepped), .before = everything()) |>
    mutate(score_n_items = unname(n_items), score_n_responses = unname(n_responses)) |>
    mutate(score_type = "ability", scoring_model = mod_spec_str(mod_spec),
           registry_version = registry_version(mod_spec))
}

#' Scores from CAT
#'
#' @param runs run data from one task and one dataset
#' @export
score_cat <- \(runs) {
  message(glue::glue('--Using CAT scoring'))
  runs |>
    filter(!is.na(.data$test_comp_theta_estimate)) |>
    select("run_id", score = "test_comp_theta_estimate", score_se = "test_comp_theta_se") |>
    mutate(score_type = "ability_cat")
}

#' Scores for PA -- deprecated
#'
#' @keywords internal
#' @param trial_data_task trial data from one task and one dataset
#' @param dataset dataset
score_pa <- \(trial_data_task, dataset)  {
  message(glue::glue('--Using PA scoring'))

  pa_max_trials <- list(
    pilot_western_ca_main = 57,
    pilot_uniandes_co_bogota = 20,
    pilot_uniandes_co_rural = 20
  )
  if (!(dataset %in% names(pa_max_trials))) {
    message(glue::glue("Can't rescore task pa for dataset {dataset}, skipping"))
    return()
  }
  trial_data_task |>
    group_by(.data$run_id) |>
    filter(n() > 3) |>
    summarise(score = sum(.data$correct) / pa_max_trials[[dataset]]) |>
    mutate(score_type = "prop_correct")
}

#' Scores for SRE
#'
#' @param trial_data_task trial data from one task and one dataset
#' @param dataset dataset
#' @export
score_sre <- \(trial_data_task, dataset) {
  message(glue::glue('--Using SRE scoring'))

  trial_data_task |>
    group_by(.data$dataset, .data$run_id) |>
    summarise(elapsed = difftime(max(.data$timestamp), min(.data$timestamp), units = "sec"),
              net = sum(.data$correct) - sum(!.data$correct),
              score = .data$net / as.numeric(.data$elapsed),
              .groups = "drop") |>
    filter(.data$elapsed >= 30) |>
    group_by(.data$dataset) |>
    mutate(score = scale(score)[, 1],
           score_type = "guessing_adjusted_rate_scaled") |>
    ungroup() |>
    select("run_id", "score", "score_type")
    # select(-"elapsed", -"net")
}

# registry version a model spec's model record comes from: the spec's
# registry_version if given, otherwise the scoring table's version
registry_version <- \(spec) {
  if (!is.null(spec$registry_version) && !is.na(spec$registry_version)) return(spec$registry_version)
  stringr::str_extract(spec$redivis_source, "(?<=:)[^:]*$")
}

mod_spec_str <- \(spec) {
  spec[c("model_set", "subset", "itemtype", "nfact", "invariance")] |> purrr::discard(is.na) |> paste(collapse = "_")
}

#' Score
#'
#' Scores one task's trials from one dataset. The model comes from the scoring
#' table row for the task and the trials' language, or the task's
#' blank-language row (used for every language), so the trials of each
#' language in the dataset are scored with their own model; runs in a language
#' with no row are left unscored (with a message). Tasks with no row in any of
#' the trials' languages are scored by their custom scorer (sre), if any.
#'
#' @export
#'
#' @param task task
#' @param dataset dataset
#' @param trials trial data from one task and one dataset, with a `language`
#'   column
#' @param runs run data from one task and one dataset
#' @param scoring_table tibble returned by fetch_scoring_table()
#' @param registry_dir redivis directory returned by fetch_registry_dir(),
#'   used for scoring table rows with no `registry_version`
#' @param exclusions optional exclusion table (e.g. from fetch_exclusions()),
#'   applied to trials with apply_exclusions() before scoring
score <- \(task, dataset, trials, runs, scoring_table, registry_dir = NULL, exclusions = NULL) {

  message(glue::glue('Scoring data for task "{task}" and dataset "{dataset}"'))
  if (!is.null(exclusions)) trials <- apply_exclusions(trials, exclusions)

  cat_tasks <- c()
  # cat_tasks <- c("swr")
  custom_tasks <- list(sre = score_sre)
  # custom_tasks <- list(pa = score_pa, sre = score_sre)

  # model spec from scoring_table for task + each language in the trials
  languages <- unique(trials$language)
  mod_specs <- languages |> purrr::map(\(lang) get_model_spec(task, lang, scoring_table))

  if (any(!purrr::map_lgl(mod_specs, is.null))) {
    scores <- purrr::map2(languages, mod_specs, \(lang, mod_spec) {
      if (is.null(mod_spec)) {
        message(glue::glue('--No scoring model for language "{lang}", leaving its runs unscored'))
        return()
      }
      mod_rec <- get_model_record(mod_spec, registry_dir)
      score_irt(trials |> filter(.data$language %in% lang), mod_spec, mod_rec)
    }) |> purrr::list_rbind()
  } else if (task %in% cat_tasks) {
    scores <- score_cat(runs)
  } else if (task %in% names(custom_tasks)) {
    scoring_fun <- custom_tasks[[task]]
    scores <- purrr::exec(scoring_fun, trials, dataset)
  } else {
    message(glue::glue('--No scoring method found'))
    scores <- NULL
  }

  scores
}
