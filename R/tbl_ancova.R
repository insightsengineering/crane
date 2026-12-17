#' ANCOVA Table
#'
#' @description
#' Builds a table of adjusted means and treatment-vs-control contrasts
#' from a linear model (ANCOVA). The table displays, for each treatment group:
#' - n (number of observations used in the model)
#' - Adjusted Mean (least-squares mean)
#' - Difference in Adjusted Means (vs reference group)
#' - Confidence interval for the difference
#' - P-value for the difference
#'
#' The model is fit with [stats::lm()] and least-squares estimates are
#' obtained with the `emmeans` package. Contrasts use
#' `emmeans::contrast(method = "trt.vs.ctrl")` so that each non-reference
#' group is compared to the reference group only.
#'
#' The reference group is shown in the first column, followed by the other
#' groups in the order of the levels of `by` (alphabetical for a character
#' column). The examples show how to change the order.
#'
#' A group with no observations used in the model (e.g. all responses
#' missing) keeps its column, with `n` of 0 and its statistics shown as `"NE"`
#' (not estimable).
#'
#' @param data (`data.frame`)\cr
#'   Analysis data set, typically one parameter/visit subset.
#' @param formula (`formula`)\cr
#'   Model formula passed to [stats::lm()]. The left-hand side is the
#'   response (e.g. `CHG`), the right-hand side includes the treatment variable
#'   and any covariates (e.g. `CHG ~ TRT01A + BASE`).
#' @param by ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   Column in `data` identifying treatment groups. This variable must also
#'   appear on the right-hand side of `formula`. Used for column headers.
#' @param ref_group (`string`)\cr
#'   Level of `by` that is the reference (control) group. Contrasts are
#'   computed as each non-reference group minus this group.
#' @param conf.level (scalar `numeric`)\cr
#'   Confidence level for the difference in adjusted means.
#'   Default is `0.95`.
#' @param adjust (`string`)\cr
#'   Multiplicity adjustment method for contrasts, passed to
#'   [`emmeans::contrast()`]. Common choices: `"none"` (no adjustment,
#'   default), `"dunnett"`, `"mvt"`, `"bonferroni"`, `"sidak"`.
#'   `"dunnett"` uses the `emmeans` approximation of Dunnett's method
#'   (`"dunnettx"`), while `"mvt"` computes the exact Dunnett adjustment from
#'   the multivariate t distribution by simulation: set a seed with
#'   [set.seed()] for reproducible results.
#'   Tukey is not appropriate for treatment-vs-control contrasts: `emmeans`
#'   replaces `"tukey"` with the Sidak method.
#'   See [`emmeans::summary.emmGrid()`] for all options.
#' @param label (`string`)\cr
#'   Label for the top-level row in the table. Defaults to the label attribute
#'   of the response variable, or the variable name if no label exists.
#'   When used inside `tbl_strata(strata = PARAM)`, pass the parameter value
#'   (e.g. `unique(data$PARAM)`) so each sub-table is labeled correctly.
#' @param denominator (`data.frame`)\cr
#'   Optional data frame with one row per subject (typically `ADSL`), used for
#'   the header Ns: each column header shows `(N = <count>)`, the number of
#'   rows of its group in `denominator`. Groups of `denominator` that are not
#'   in `data` are ignored. When `NULL`, the headers show the group names only.
#'
#' @returns A `'gtsummary'` table of class `c("tbl_ancova", "gtsummary")`.
#'
#' @examplesIf requireNamespace("emmeans", quietly = TRUE)
#' df_sodium <- cards::ADLB |>
#'   dplyr::filter(PARAMCD == "SODIUM", AVISIT == "Week 8")
#'
#' # Simple ANCOVA with baseline covariate
#' tbl_ancova(
#'   df_sodium,
#'   formula = CHG ~ TRTA + BASE,
#'   by = TRTA,
#'   ref_group = "Placebo"
#' )
#'
#' # With denominator for header Ns
#' tbl_ancova(
#'   df_sodium,
#'   formula = CHG ~ TRTA + BASE,
#'   by = TRTA,
#'   ref_group = "Placebo",
#'   denominator = cards::ADSL
#' )
#'
#' # With custom label (e.g. parameter name inside tbl_strata)
#' tbl_ancova(
#'   df_sodium,
#'   formula = CHG ~ TRTA + BASE,
#'   by = TRTA,
#'   ref_group = "Placebo",
#'   label = "Sodium (mmol/L)"
#' )
#'
#' # With Dunnett's multiplicity adjustment
#' tbl_ancova(
#'   df_sodium,
#'   formula = CHG ~ TRTA + BASE,
#'   by = TRTA,
#'   ref_group = "Placebo",
#'   adjust = "dunnett"
#' )
#'
#' # Column order: the reference group first, then the other groups in the
#' # order of the factor levels
#' tbl <- df_sodium |>
#'   dplyr::mutate(TRTA = factor(TRTA, levels = c(
#'     "Xanomeline Low Dose", "Xanomeline High Dose", "Placebo"
#'   ))) |>
#'   tbl_ancova(
#'     formula = CHG ~ TRTA + BASE,
#'     by = TRTA,
#'     ref_group = "Placebo"
#'   )
#' tbl
#'
#' # Move the reference group, always in column `stat_1`, to the last column
#' tbl |>
#'   gtsummary::modify_table_body(
#'     ~ dplyr::relocate(.x, "stat_1", .after = dplyr::last_col())
#'   )
#' @export
tbl_ancova <- function(data,
                       formula,
                       by,
                       ref_group,
                       conf.level = 0.95,
                       adjust = "none",
                       label = NULL,
                       denominator = NULL) {
  set_cli_abort_call()

  # input checks ---------------------------------------------------------------
  check_not_missing(data)
  check_not_missing(formula)
  check_not_missing(ref_group)

  check_class(data, "data.frame")
  check_class(formula, "formula")
  check_string(ref_group)
  check_scalar(conf.level)
  check_range(conf.level, range = c(0, 1))
  check_string(adjust)
  if (!is.null(label)) check_string(label)
  if (!is.null(denominator)) check_class(denominator, "data.frame")
  check_pkg_installed("emmeans")

  by <- dplyr::select(data, {{ by }}) |> names()
  check_scalar(by, allow_empty = FALSE)

  if (!by %in% all.vars(rlang::f_rhs(formula))) {
    cli::cli_abort(
      "The {.arg by} column {.val {by}} must be on the right-hand side of {.arg formula}.",
      call = get_cli_abort_call()
    )
  }
  if (!ref_group %in% unique(data[[by]])) {
    cli::cli_abort(
      "{.arg ref_group} value {.val {ref_group}} not found in column {.val {by}}.",
      call = get_cli_abort_call()
    )
  }
  if (!is.null(denominator) && !by %in% names(denominator)) {
    cli::cli_abort(
      "The {.arg denominator} data frame must contain the {.arg by} column {.val {by}}.",
      call = get_cli_abort_call()
    )
  }

  # reference group first: emmeans compares each level with it, and the table
  # shows it in the first column
  data[[by]] <- stats::relevel(factor(data[[by]]), ref = ref_group)
  trt_levels <- levels(data[[by]])

  # fit model and compute emmeans ----------------------------------------------
  # `construct_model()` keeps `data` in the model call, so emmeans recovers the
  # rows the model used (do not pass `data` to emmeans: it would use every row)
  mod <- cardx::construct_model(data = data, formula = formula, method = "lm", package = "stats")
  emm <- emmeans::emmeans(mod, specs = by)

  # groups with no observations used in the model are not in the emmeans grid
  model_levels <- levels(emm)[[by]]
  if (!ref_group %in% model_levels) {
    cli::cli_abort(
      "The {.arg ref_group} {.val {ref_group}} has no observations used in the model.",
      call = get_cli_abort_call()
    )
  }

  # LS means -------------------------------------------------------------------
  emm_summary <- summary(emm, calc = c(n = ".wgt.")) |>
    dplyr::as_tibble() |>
    dplyr::select(group = all_of(by), "n", estimate = "emmean") |>
    dplyr::mutate(group = as.character(.data$group))

  # contrasts (treatment vs control) -------------------------------------------
  # `trt.vs.ctrl` returns one contrast per non-reference group, in level order.
  # Its labels are not parsed: emmeans wraps names such as "Drug-X" in parentheses.
  contr_summary <- emmeans::contrast(emm, method = "trt.vs.ctrl", ref = ref_group, adjust = adjust) |>
    summary(infer = TRUE, level = conf.level) |>
    dplyr::as_tibble() |>
    dplyr::mutate(group = setdiff(model_levels, ref_group)) |>
    dplyr::select(
      "group",
      mean.diff = "estimate", conf.low = "lower.CL", conf.high = "upper.CL", "p.value"
    )

  # build ARD for tbl_ard_summary ----------------------------------------------
  endpoint_var <- all.vars(formula)[1]
  endpoint_label <- label %||% attr(data[[endpoint_var]], "label") %||% endpoint_var

  ard <- .build_ancova_ard(
    emm_summary = emm_summary,
    contr_summary = contr_summary,
    by = by,
    trt_levels = trt_levels,
    endpoint_var = endpoint_var
  )
  if (!is.null(denominator)) {
    # header Ns per group; groups that are not in `data` become NA and are dropped
    denominator[[by]] <- factor(denominator[[by]], levels = trt_levels)
    ard <- cards::bind_ard(ard, cards::ard_tabulate(denominator, variables = all_of(by)))
  }

  # build gtsummary table ------------------------------------------------------
  ci_label <- paste0(conf.level * 100, "% CI for Difference in Adjusted Means")
  contrast_labels <- c("Difference in Adjusted Means", ci_label, "P-value")

  tbl <- gtsummary::tbl_ard_summary(
    cards = ard,
    by = all_of(by),
    type = everything() ~ "continuous2",
    statistic = everything() ~ c(
      "{n}",
      "{estimate}",
      "{mean.diff}",
      "({conf.low}, {conf.high})",
      "{p.value}"
    ),
    label = everything() ~ endpoint_label
  )

  # the reference group is not compared with itself: blank its contrast cells
  ref_column <- tbl$table_styling$header |>
    dplyr::filter(.data$modify_stat_level %in% ref_group) |>
    dplyr::pull("column")
  tbl <- tbl |>
    gtsummary::modify_table_body(
      ~ .x |>
        dplyr::mutate(
          label = dplyr::if_else(.data$label == "(CI Lower Bound, CI Upper Bound)", ci_label, .data$label),
          dplyr::across(all_of(ref_column), ~ dplyr::if_else(.data$label %in% contrast_labels, "", .x))
        )
    )

  if (!is.null(denominator)) {
    tbl <- tbl |>
      gtsummary::modify_header(gtsummary::all_stat_cols() ~ "{level}  \n(N = {n})")
  }

  tbl$call_list <- list(tbl_ancova = match.call())
  tbl |>
    structure(
      class = c("tbl_ancova", class(tbl)),
      by = by,
      ref_group = ref_group,
      conf.level = conf.level,
      adjust = adjust
    )
}


# Assembles the ARD (Analysis Results Dataset) of the table: one row per group
# and statistic, with the groups as factors in the column order (reference
# first). `n` and the adjusted mean come from `emm_summary`, the mean
# difference, CI bounds and p-value from `contr_summary`. The reference group
# gets NA for the contrast statistics, and a group with no observations used in
# the model gets `n` of 0 and NA for the others, so the table structure is
# uniform. NA is formatted as "NE" (not estimable).
.build_ancova_ard <- function(emm_summary, contr_summary, by, trt_levels, endpoint_var) {
  stat_labels <- c(
    n = "n",
    estimate = "Adjusted Mean",
    mean.diff = "Difference in Adjusted Means",
    conf.low = "CI Lower Bound",
    conf.high = "CI Upper Bound",
    p.value = "P-value"
  )

  dplyr::tibble(group = trt_levels) |>
    dplyr::left_join(emm_summary, by = "group") |>
    dplyr::left_join(contr_summary, by = "group") |>
    dplyr::mutate(
      n = dplyr::coalesce(as.integer(.data$n), 0L),
      # list columns keep each statistic's type (`n` stays integer)
      dplyr::across(-"group", as.list)
    ) |>
    tidyr::pivot_longer(-"group", names_to = "stat_name", values_to = "stat") |>
    dplyr::mutate(
      group1 = by,
      group1_level = map(.data$group, \(x) factor(x, levels = trt_levels)),
      variable = endpoint_var,
      context = "continuous",
      stat_label = unname(stat_labels[.data$stat_name]),
      fmt_fun = map(.data$stat_name, \(x) {
        switch(x,
          "n" = label_roche_number(),
          "p.value" = label_roche_pvalue(),
          label_roche_number(digits = 2)
        )
      }),
      warning = list(NULL),
      error = list(NULL)
    ) |>
    dplyr::select(-"group") |>
    cards::as_card() |>
    cards::tidy_ard_column_order()
}
