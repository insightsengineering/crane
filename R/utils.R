case_switch <- function(..., .default = NULL) {
  dots <- dots_list(...)

  for (f in dots) {
    if (isTRUE(eval(f_lhs(f), envir = attr(f, ".Environment")))) {
      return(eval(f_rhs(f), envir = attr(f, ".Environment")))
    }
  }

  return(.default)
}

# function to estimate default decimal places to display for tbl_roche_summary()
.guess_roche_summary_digits <- function(data, include) {
  set_cli_abort_call()
  cards::process_selectors(data, include = {{ include }})

  stat_meas <- c("mean", "sd", "var", "median", "p25", "p50", "p75") # dp = max(DP) + 1
  stat_fixed_cts <- c("min", "max", "sum", "n") # dp = max(DP)
  stat_fixed_cat <- c("n", "N", "N_obs", "N_miss", "N_nonmiss") # dp = 0
  stat_pct <- c("p", "p_miss", "p_nonmiss") # dp = 1

  lapply(
    include,
    function(var) {
      # continuous variables
      if (is.numeric(data[[var]])) {
        # get max digits for variable
        max_dp <- max(vapply(data[[var]], .count_dp, FUN.VALUE = numeric(1)))
        c(
          rep(list(label_roche_number(digits = max_dp + 1)), length(stat_meas)),
          rep(list(label_roche_number(digits = max_dp)), length(stat_fixed_cts))
        ) |>
          stats::setNames(c(stat_meas, stat_fixed_cts))
        # non-continuous variables
      } else {
        c(
          rep(list(label_roche_number(digits = 0)), length(stat_fixed_cat)),
          rep(list(label_roche_percent(digits = 1, scale = 100)), length(stat_pct))
        ) |>
          stats::setNames(c(stat_fixed_cat, stat_pct))
      }
    }
  ) |>
    stats::setNames(include)
}

# function to count decimal places in a number
.count_dp <- function(x) {
  if (is.na(x)) {
    return(0)
  } else if (abs(x - round(x)) > .Machine$double.eps^0.5) {
    nchar(strsplit(format(x, scientific = FALSE, trim = FALSE), ".", fixed = TRUE)[[1]][[2]])
  } else {
    return(0)
  }
}

#' Can SAS Estimate a Kaplan-Meier Quantile?
#'
#' SAS `PROC LIFETEST` takes the quantile `p` as the first time the curve drops
#' below `1 - p`, or the midpoint of the step where it is exactly `1 - p`. When the
#' curve never drops below `1 - p` the quantile cannot be estimated, where
#' `quantile.survfit()` returns the midpoint of the last step, up to the last
#' censored time.
#'
#' @param min_surv (`numeric`)\cr
#'   Lowest point of the Kaplan-Meier curve.
#' @param probs (`numeric`)\cr
#'   Quantile probabilities.
#'
#' @returns a logical vector, `TRUE` for the quantiles that can be estimated.
#' @keywords internal
#' @noRd
.is_km_quantile_estimable <- function(min_surv, probs) {
  # same tolerance as quantile.survfit() for a step exactly at 1 - p
  min_surv < 1 - probs - sqrt(.Machine$double.eps)
}

#' Check if formula contains namespace
#' @keywords internal
#' @noRd
.check_formula_for_namespace <- function(model_formula) {
  formula_str <- paste(deparse(model_formula), collapse = " ")
  if (grepl("\\b[a-zA-Z][a-zA-Z0-9.]*::", formula_str)) {
    cli::cli_abort(
      "{.arg model_formula} must be specified without namespace.",
      call = get_cli_abort_call()
    )
  }
}
