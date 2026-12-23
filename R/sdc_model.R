#' Disclosure control for models
#'
#' @description Checks if your model complies to RDC rules. Checks for overall
#'   number of entities and number of entities for each level of dummy
#'   variables.
#'
#' @inheritParams common_arguments
#'
#' @param data [data.frame] which was used to build the model.
#'
#' @importFrom data.table is.data.table as.data.table fsetequal rbindlist :=
#'   %flike% set
#' @importFrom broom augment tidy
#' @importFrom stats model.frame na.omit
#' @importFrom checkmate assert_data_frame assert_string
#'
#' @return A [list] of class `sdc_model` with detailed information about
#'   options, settings, and compliance with the distinct entities criterion.
#'
#' @examples
#' # Check simple models
#' model_1 <- lm(y ~ x_1 + x_2, data = sdc_model_DT)
#' sdc_model(data = sdc_model_DT, model = model_1, id_var = "id")
#'
#' model_2 <- lm(y ~ x_1 + x_2 + x_3, data = sdc_model_DT)
#' sdc_model(data = sdc_model_DT, model = model_2, id_var = "id")
#'
#' model_3 <- lm(y ~ x_1 + x_2 + dummy_3, data = sdc_model_DT)
#' sdc_model(data = sdc_model_DT, model = model_3, id_var = "id")
#'
#' @details For `fixest` models (such as `fixest::feols()`), `sdc_model()`
#'   derives the estimation sample from `obs_selection` and checks
#'   `data` dimensions and formula variable names instead of extracting
#'   `model.frame()`, which returns an empty list for `fixest` objects.
#'   Absorbed fixed effects are accounted for in the estimation sample and
#'   overall `distinct_ids` count, while only non-absorbed regression terms
#'   are checked individually. `fixest::i()` terms are supported for
#'   unbinned categorical variables. `fixest_multi` objects, instrumental
#'   variable `fixest` models, and wrapped or transformed terms such as
#'   `factor()`, `log()`, or lags are not supported.
#'
#' @export
#'
sdc_model <- function(data, model, id_var = getOption("sdc.id_var"), fill_id_var = FALSE) {
  var_level <- var <- level <- NULL # to silence NSE notes in RCMD check

  # input checks ----
  checkmate::assert_data_frame(data)
  if (!data.table::is.data.table(data)) {
    data <- data.table::as.data.table(data)
  }
  col_names <- names(data)

  checkmate::assert_string(id_var)
  checkmate::assert_subset(id_var, choices = col_names)

  checkmate::assert_true(exists("model"))

  if (inherits(model, "fixest_multi")) {
    stop(
      "Models of class 'fixest_multi' are not supported. ",
      "Check individual submodels instead."
    )
  }

  obs_idx <- NULL
  if (inherits(model, "fixest")) {
    if (!is.null(model$fml_all$iv)) {
      stop(
        "Instrumental variable 'fixest' models are not supported ",
        "by sdc_model()."
      )
    }
    fml_list <- if (!is.null(model$fml_all)) model$fml_all else list(model$fml)
    fml_vars <- unique(
      unlist(lapply(fml_list, all.vars), use.names = FALSE)
    )
    if (
      (!is.null(model$nobs_origin) && nrow(data) != model$nobs_origin) ||
        !all(fml_vars %in% names(data))
    ) {
      stop("'data' is not the data.frame which was used in 'model'.")
    }
    obs_idx <- seq_len(nrow(data))
    for (sel in model$obs_selection) {
      obs_idx <- obs_idx[sel]
    }
    if (!is.null(model$nobs) && length(obs_idx) != model$nobs) {
      stop("'data' is not the data.frame which was used in 'model'.")
    }
    model_vars <- setdiff(fml_vars, id_var)
  } else {
    # Extract model_frame (if possible) to check if 'data' is the same
    # data which was used in 'model'. This check is only meaningful if the
    # model_frame can actually be extracted using model.frame().
    raw_mf <- tryCatch(model.frame(model), error = function(error) NULL)
    if (is.data.frame(raw_mf) && ncol(raw_mf) > 0L) {
      model_frame <- data.table::as.data.table(raw_mf)
      if (!data.table::fsetequal(
        stats::na.omit(model_frame),
        stats::na.omit(data[, names(model_frame), with = FALSE])
      )) {
        stop("'data' is not the data.frame which was used in 'model'.")
      }
    } else {
      model_frame <- data
    }


    # check if model is supported by broom::augment() ... ----
    data_model <- tryCatch(
      broom::augment(model, data = model_frame),
      error = function(error) {
        paste("Models of class'", class(model), "'are not (yet) supported.")
      }
    )

    # ... and extract the model_frame / model_dt
    model_vars <- setdiff(
      names(data_model),
      c(
        ".fitted", ".se.fit", ".resid", ".hat", ".sigma", ".cooksd", ".std.resid",
        ".rownames", ".cluster",
        id_var
        # exclude id_var because it will will be added below anyway. It might be
        # listed here, if it's used for clustering in felm() for example.
      )
    )
  }
  names(model_vars) <- model_vars

  # fill id's ----
  if (isTRUE(fill_id_var)) {
      id_na_idx <- which(is.na(data[[id_var]]))
      fill_na(data, id_var, id_na_idx)

      # reset to NA in order to leave the data unchanged
      on.exit(
          data.table::set(data, i = id_na_idx, j = id_var, value = NA),
          add = TRUE
      )
  }

  model_dt <- stats::na.omit(
    if (is.null(obs_idx)) {
      data[, c(id_var, model_vars), with = FALSE]
    } else {
      data[obs_idx, c(id_var, model_vars), with = FALSE]
    }
  )


  # general check for number of distinct ID's ----
  distinct_ids <- structure(
    check_distinct_ids(model_dt, id_var),
    class = c("sdc_distinct_ids", "data.table", "data.frame")
  )
  # warning about too few distinct ID's are gathered and thrown below

  # column preprocessing ----
  is_dummy <- vapply(
    model_dt[, !id_var, with = FALSE],
    is_dummy,
    FUN.VALUE = logical(1L)
  )
  dummy_vars <- names(is_dummy)[is_dummy]
  names(dummy_vars) <- dummy_vars

  other_vars <- setdiff(model_vars, dummy_vars)
  names(other_vars) <- other_vars

  # Set all non-zero values to "<non-zero>" and all zero values to "<zero>".
  # This makes it possible to check the number of distinct id's for continuous
  # variables.
  for (var in other_vars) {
    data.table::set(
      model_dt,
      j = var,
      value = data.table::fifelse(model_dt[[var]] == 0L, "<zero>", "<non-zero>")
    )
    attr(model_dt[[var]], "was_continuous") <- TRUE
  }


  # create data.table of possible variable level combinations which is needed to
  # find the correct variable name corresponding to a level combination / term
  # from the model.
  var_levels <- lapply(model_vars, function(x) {
    dt <- data.table::CJ(var = x, level = unique(as.character(model_dt[[x]])))
    dt[, var_level := paste0(var, level)]
  })
  var_levels <- data.table::rbindlist(var_levels)


  # find terms from the model
  raw_terms <- broom::tidy(model)[["term"]]
  if (is.null(raw_terms)) {
    raw_terms <- character(0L)
  }
  terms <- if (inherits(model, "fixest") && length(raw_terms) > 0L) {
    gsub("::", "", raw_terms, fixed = TRUE)
  } else {
    raw_terms
  }
  terms_split <- strsplit(terms, split = ":", fixed = TRUE)

  # find corresponding variables to terms
  term_vars <- lapply(seq_along(terms_split), function(i) {
    x <- terms_split[[i]]
    # unlist() drops all non-dummy variables. This is fine, because possible
    # problems would be caught during the simple distinct id checks for dummy
    # variables
    matched <- unlist(lapply(x, function(y) {
      unique(
        var_levels[var_level %in% paste0(y, c("", "<zero>", "<non-zero>")), var]
      )
    }))
    if (
      inherits(model, "fixest") &&
        raw_terms[[i]] != "(Intercept)" &&
        length(matched) != length(x)
    ) {
      stop(
        "Unsupported term syntax in 'fixest' model: '",
        raw_terms[[i]],
        "'."
      )
    }
    matched
  })

  # drop empty items
  term_vars <- unique(term_vars[lengths(term_vars) > 0L])
  names(term_vars) <- vapply(
    term_vars, paste0, collapse = ":", FUN.VALUE = character(1L)
  )

  # actual tests for distinct ID's for plainvariables and interactions ----
  interactions <- term_vars[grep(":", fixed = TRUE, names(term_vars))]

  plain_vars <- setdiff(term_vars, interactions)
  names(plain_vars) <- plain_vars

  plain_var_list <- lapply(plain_vars, function(x) {
    structure(
      check_distinct_ids(model_dt, id_var, val_var = x, by = x),
      class = c("sdc_distinct_ids", "data.table", "data.frame")
    )
  })

  interactions_list <- mapply(
    interactions, names(interactions),
    SIMPLIFY = FALSE,
    FUN = function(x, name_x) {
      inter_df <- data.table::copy(model_dt)
      inter_df[
        j = (name_x) := do.call(paste, args = c(.SD, sep = ":")),
        .SDcols = x
      ]

      structure(
        check_distinct_ids(inter_df, id_var, val_var = name_x, by = name_x),
        class = c("sdc_distinct_ids", "data.table", "data.frame")
      )
    })

  # combine distinct ID results from plain vars and interactions (and warn if
  # necessary)
  term_list <- c(plain_var_list, interactions_list)
  warn_distinct_ids(append(list(distinct_ids = distinct_ids), term_list))


  # return list with all messages and results
  structure(
    list(
      options = list_options(),
      settings = list_arguments(id_var = id_var, fill_id_var = fill_id_var),
      distinct_ids = distinct_ids,
      terms = term_list
    ),
    class = c("sdc_model", "list")
  )
}


conditional_print <- function(list) {
  distinct_ids <- NULL # removes NSE notes in R CMD check

  problems <- vapply(
    list,
    function(x) {
      var_names <- setdiff(names(x), "distinct_ids")
      x_non_zero <- subset_zero(x, var_names)
      nrow(x_non_zero[distinct_ids < getOption("sdc.n_ids", 5L)]) > 0L
    },
    FUN.VALUE = logical(1L)
  )
  for (i in seq_along(problems)) {
    if (problems[[i]] | getOption("sdc.info_level", 1L) > 1L) {
      print(list[i])
    }
  }
}
