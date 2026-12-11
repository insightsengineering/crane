#' Subgroup Analyses
#'
#' Function adapted from `gtforester::tbl_subgroups()`.
#'
#' @inheritParams gtsummary::tbl_strata
#' @importFrom cards ard_tabulate_value
#' @param rsp ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   Variable to use in responder rate calculations.
#' @param by ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   Variable to make comparison between groups.
#' @param subgroups ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   Variables to perform stratified analyses for.
#' @param time_to_event ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   Variable to use in time-to-event analyses. If specified, the mid table
#'   shows n (subjects), Events (from `rsp`), and the Kaplan-Meier median per arm
#'   instead of responder rates. The total column shows Total Events instead of Total n.
#'   As in SAS `PROC LIFETEST`, the median is the first time the Kaplan-Meier curve
#'   drops below 0.5 (the midpoint of the step where it is exactly 0.5); when the curve
#'   never drops below 0.5 the median cannot be estimated and shows `"NE"`.
#'
#' @returns a 'gtsummary' table
#'
#' @examplesIf identical(Sys.getenv("NOT_CRAN"), "true")
#' set.seed(1)
#'
#' # prepare sample data
#' df_adtte <- data.frame(
#'   time = rexp(100, rate = 0.1),
#'   status = sample(c(0, 1), 100, replace = TRUE),
#'   arm = sample(c("Arm A", "Arm B"), 100, replace = TRUE),
#'   grade = sample(c("I", "II"), 100, replace = TRUE),
#'   strata = sample(c("1", "2"), 100, replace = TRUE)
#' ) |>
#'   mutate(arm = relevel(factor(arm), ref = "Arm A")) # Set Reference
#'
#' # logistic regression -------------------------------------------------------
#' df_adtte |>
#'   tbl_roche_subgroups(
#'     rsp = "status",
#'     by = "arm",
#'     subgroups = c("grade"),
#'     .tbl_fun =
#'       ~ glm(status ~ arm, data = .x) |>
#'         tbl_regression(
#'           show_single_row = arm,
#'           exponentiate = TRUE # , tidy_fun = broom.helpers::tidy_parameters
#'         )
#'   ) |>
#'   modify_header(starts_with("estimate") ~ "**Odds Ratio**")
#'
#' @examplesIf rlang::is_installed("survival")
#' # coxph regression ----------------------------------------------------------
#' # please use browser() inside .tbl_fun to check if the coxph model throws an error
#' # and use tryCatch to modify the input/output accordingly
#' \donttest{
#' df_adtte |>
#'   tbl_roche_subgroups(
#'     rsp = status,
#'     by = arm,
#'     time_to_event = time, # Specify time variable for time-to-event analyses (different mid table)
#'     subgroups = c(grade, strata),
#'     ~ survival::coxph( # Please use coxph for time-to-event analyses
#'       survival::Surv(time, status) ~ arm,
#'       data = .x,
#'       ties = "exact"
#'     ) |> # Exact Ties
#'       tbl_regression(
#'         show_single_row = arm,
#'         exponentiate = TRUE # Get Hazard Ratios
#'       )
#'   ) |>
#'   modify_header(starts_with("estimate") ~ "**Hazard Ratio**")
#' }
#' @export
tbl_roche_subgroups <- function(data, rsp, by, subgroups, .tbl_fun, time_to_event = NULL) {
  set_cli_abort_call()

  # check inputs ---------------------------------------------------------------
  check_not_missing(data)
  check_not_missing(rsp)
  check_not_missing(by)
  check_not_missing(subgroups)
  check_not_missing(.tbl_fun)
  check_data_frame(data)
  cards::process_selectors(data,
    rsp = {{ rsp }}, by = {{ by }}, subgroups = {{ subgroups }},
    time_to_event = {{ time_to_event }}
  )
  check_string(rsp)
  check_string(by)
  check_string(time_to_event, allow_empty = TRUE)
  check_binary(data[[rsp]])
  check_class(subgroups, "character")
  check_class(.tbl_fun, c("formula", "function"))

  # Augment data with a dummy variable for the 'All Participants' row
  overall_rowname <- "All Participants"
  data_aug <- data |> dplyr::mutate(..overall.. = overall_rowname)
  all_vars <- c("..overall..", subgroups)

  # subgroup analyses
  roche_subgroups_tbl <-
    all_vars |>
    map(
      \(x) {
        is_tte <- length(time_to_event) > 0
        list(
          # total n (binary) or total events (time-to-event)
          gtsummary::tbl_strata(
            data = data_aug,
            strata = dplyr::all_of(x),
            .tbl_fun = if (is_tte) {
              ~ .x |>
                gtsummary::tbl_summary(
                  include = dplyr::all_of(rsp),
                  statistic = gtsummary::everything() ~ "{n}",
                  missing = "no"
                )
            } else {
              ~ .x |>
                gtsummary::tbl_summary(
                  include = dplyr::all_of(rsp),
                  statistic = gtsummary::everything() ~ "{N}",
                  missing = "no"
                )
            },
            .combine_with = "tbl_stack",
            .combine_args = if (x == "..overall..") {
              list(group_header = NULL, quiet = TRUE)
            } else {
              list(quiet = TRUE)
            }
          ) |>
            gtsummary::modify_header(
              stat_0 ~ ifelse(is_tte, "**Total Events**", "**Total n**")
            ),
          # responder or time-to-event median statistics
          gtsummary::tbl_strata(
            data = data_aug,
            strata = dplyr::all_of(x),
            .tbl_fun =
              ~ .x |>
                gtsummary::tbl_strata(
                  strata = dplyr::all_of(by),
                  .tbl_fun = ~ .make_mid_tbl(dt = .x, vars = c("rsp" = rsp, "time_to_event" = time_to_event))
                ),
            .combine_with = "tbl_stack",
            .combine_args = if (x == "..overall..") {
              list(group_header = NULL, quiet = TRUE)
            } else {
              list(quiet = TRUE)
            }
          ),
          # comparison statistics
          gtsummary::tbl_strata(
            data = data_aug,
            strata = dplyr::all_of(x),
            .tbl_fun = .tbl_fun,
            .combine_with = "tbl_stack",
            .combine_args = if (x == "..overall..") {
              list(group_header = NULL, quiet = TRUE)
            } else {
              list(quiet = TRUE)
            }
          ) |>
            gtsummary::modify_header(estimate = "**estimate**")
        ) |>
          gtsummary::tbl_merge(tab_spanner = FALSE, merge_vars = c("groupname_col", "tbl_id1", "row_type")) |>
          gtsummary::modify_column_hide(c("label_2", "label_3")) |>
          # add a header row for the variable
          gtsummary::modify_table_body(
            function(table_body) {
              if (any(grepl(pattern = overall_rowname, table_body))) {
                return(
                  table_body |>
                    dplyr::mutate(label_1 = overall_rowname)
                )
              }
              dplyr::bind_rows(
                dplyr::tibble(
                  variable = x,
                  row_type = "label",
                  label_1 = attr(data[[x]], "label") %||% x
                ),
                table_body |>
                  dplyr::mutate(
                    variable = x,
                    label_1 = .data$groupname_col,
                    row_type = "level"
                  ) |>
                  dplyr::select(-dplyr::any_of("groupname_col"))
              )
            }
          )
      }
    ) |>
    # stack overall and subgroup analyses
    gtsummary::tbl_stack() |>
    gtsummary::modify_header(label_1 ~ "**Baseline Risk Factors**") |>
    gtsummary::remove_footnote_header() |>
    gtsummary::remove_abbreviation()


  attr(roche_subgroups_tbl, "by") <- levels(factor(data[[by]]))

  class(roche_subgroups_tbl) <- c("tbl_roche_subgroups", class(roche_subgroups_tbl))

  roche_subgroups_tbl
}


# Build the per-arm summary table for the middle section of tbl_roche_subgroups.
# For binary outcomes: n Response (%)
# For time-to-event: n, Events, Median
.make_mid_tbl <- function(dt, vars) {
  if ("time_to_event" %in% names(vars) && length(vars[["time_to_event"]]) > 0) {
    rsp_var <- vars[["rsp"]]
    tte_var <- vars[["time_to_event"]]

    # n of the time-to-event variable and its Kaplan-Meier median, in place of the
    # arithmetic median
    ard_tte <- cards::ard_continuous(
      dt,
      variables = dplyr::all_of(tte_var),
      statistic = cards::everything() ~ cards::continuous_summary_fns(c("N", "median")),
      stat_label = cards::everything() ~ list(N = "n")
    ) |>
      cards::update_ard_fmt_fun(stat_names = "median", fmt_fun = label_roche_number(digits = 1))
    ard_tte$stat[ard_tte$stat_name == "median"] <- list(.calc_km_median(dt[[tte_var]], dt[[rsp_var]]))

    # Event count from the response indicator
    ard_events <- cards::ard_tabulate_value(
      dt,
      variables = dplyr::all_of(rsp_var),
      stat_label = cards::everything() ~ list(n = "Events")
    )
    # Align variable name so tbl_ard_wide_summary treats them as one row
    ard_events$variable <- tte_var

    # Both ARDs emit an "N" row; keep only the event count from the response ARD
    # so each stat_name is unique. gtsummary (>= 2.6.0) collapses duplicate
    # stat_name rows into a list column otherwise, which renders as literal
    # `list("5")` strings.
    ard_combined <- dplyr::bind_rows(
      ard_tte,
      dplyr::filter(ard_events, .data$stat_name == "n")
    )

    out <- ard_combined |>
      gtsummary::tbl_ard_wide_summary(
        include = dplyr::all_of(tte_var),
        statistic = c("{N}", "{n}", "{median}")
      ) |>
      gtsummary::modify_header(
        stat_1 ~ "**n**",
        stat_2 ~ "**Events**",
        stat_3 ~ "**Median (Months)**"
      )
  } else {
    out <- dt |>
      cards::ard_tabulate_value(
        variables = dplyr::all_of(vars[["rsp"]]),
        stat_label = cards::everything() ~ list(N = "n", n = "responders", p = "response")
      ) |>
      gtsummary::tbl_ard_wide_summary(
        include = dplyr::all_of(vars[["rsp"]]),
        statistic = "{N} ({p} %)"
      ) |>
      gtsummary::modify_header(gtsummary::all_stat_cols() ~ "**n Response (%)**")
  }

  out
}

#' Kaplan-Meier median survival time as in SAS PROC LIFETEST
#'
#' The first time the curve drops below 0.5, or the midpoint of the step where it
#' is exactly 0.5. When the curve never drops below 0.5 the median cannot be
#' estimated; `quantile.survfit()` would return the midpoint of the last step
#' instead, up to the last censored time.
#'
#' @param time (`numeric`)\cr time to event.
#' @param event (`numeric` or `logical`)\cr event indicator.
#'
#' @returns a number, `NA` when the median cannot be estimated.
#' @keywords internal
#' @noRd
.calc_km_median <- function(time, event) {
  fit <- survival::survfit(survival::Surv(time, event) ~ 1)
  # same tolerance as quantile.survfit() for a step exactly at 0.5
  if (!any(fit$surv < 0.5 - sqrt(.Machine$double.eps))) {
    return(NA_real_)
  }
  unname(stats::quantile(fit, probs = 0.5, conf.int = FALSE))
}
