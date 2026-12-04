skip_if_pkg_not_installed("emmeans")

df_ancova <- cards::ADLB |>
  dplyr::filter(
    PARAMCD == "SODIUM",
    AVISIT == "Week 8"
  ) |>
  dplyr::mutate(TRTA = factor(TRTA))


test_that("tbl_ancova() works with default settings", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo"
    )
  )

  expect_s3_class(tbl, "tbl_ancova")
  expect_s3_class(tbl, "gtsummary")
  expect_equal(names(tbl$call_list), "tbl_ancova")
  expect_equal(unique(tbl$table_body$variable), "CHG")

  # table has the expected row labels
  labels <- tbl$table_body$label[tbl$table_body$row_type == "level"]
  expect_equal(
    labels,
    c(
      "n", "Adjusted Mean", "Difference in Adjusted Means",
      "95% CI for Difference in Adjusted Means", "P-value"
    )
  )

  # reference group has blank contrast cells
  ref_col <- tbl$table_body |>
    dplyr::filter(.data$label == "Difference in Adjusted Means") |>
    dplyr::pull("stat_1")
  expect_equal(ref_col, "")

  expect_snapshot(as.data.frame(tbl))
})


test_that("tbl_ancova() statistics match the lm() fit", {
  # missing values in the response and in a covariate: the model drops those rows
  df_na <- cards::ADLB |>
    dplyr::filter(PARAMCD == "SODIUM", AVISIT %in% c("Week 8", "Week 16")) |>
    dplyr::mutate(TRTA = factor(TRTA))
  df_na$CHG[c(1, 5)] <- NA
  df_na$BASE[c(2, 9)] <- NA

  tbl <- tbl_ancova(
    data = df_na,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo"
  )
  ard <- tbl$cards$tbl_ard_summary |>
    dplyr::filter(.data$context == "continuous") |>
    dplyr::mutate(
      group1_level = as.character(unlist(.data$group1_level)),
      stat = unlist(.data$stat)
    )

  # Placebo is the first level of `TRTA`, so the coefficients are the differences
  fit <- stats::lm(CHG ~ TRTA + BASE, data = df_na)
  base_mean <- mean(stats::model.frame(fit)$BASE)

  for (arm in c("Xanomeline High Dose", "Xanomeline Low Dose")) {
    stats <- ard |>
      dplyr::filter(.data$group1_level == arm) |>
      dplyr::pull("stat", name = "stat_name")
    coef_name <- paste0("TRTA", arm)

    expect_equal(stats[["n"]], sum(stats::model.frame(fit)$TRTA == arm))
    expect_equal(
      stats[["estimate"]],
      unname(stats::predict(fit, newdata = data.frame(TRTA = arm, BASE = base_mean)))
    )
    expect_equal(stats[["mean.diff"]], unname(stats::coef(fit)[coef_name]))
    expect_equal(
      unname(stats[c("conf.low", "conf.high")]),
      unname(stats::confint(fit)[coef_name, ])
    )
    expect_equal(stats[["p.value"]], summary(fit)$coefficients[coef_name, "Pr(>|t|)"])
  }
})


test_that("tbl_ancova() works with special characters in group names", {
  # emmeans wraps group names with `-`, `+` or `/` in parentheses in its contrast
  # labels, and the reference group name holds regex characters
  df_special <- df_ancova |>
    dplyr::mutate(TRTA = factor(
      TRTA,
      levels = c("Placebo", "Xanomeline High Dose", "Xanomeline Low Dose"),
      labels = c("Placebo (SOC) 0.5mg", "Drug A + Chemo", "Drug-B 10mg/kg")
    ))

  expect_silent(
    tbl_special <- tbl_ancova(
      data = df_special,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo (SOC) 0.5mg"
    )
  )
  tbl <- tbl_ancova(
    data = df_ancova,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo"
  )

  expect_equal(
    tbl_special$table_body[c("label", "stat_1", "stat_2", "stat_3")],
    tbl$table_body[c("label", "stat_1", "stat_2", "stat_3")]
  )
})


test_that("tbl_ancova() shows the reference group first, then the factor levels", {
  df_order <- df_ancova |>
    dplyr::mutate(TRTA = factor(
      TRTA,
      levels = c("Xanomeline Low Dose", "Xanomeline High Dose", "Placebo")
    ))

  tbl <- tbl_ancova(
    data = df_order,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo"
  )
  expect_equal(
    names(as.data.frame(tbl)),
    c("Characteristic", "Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
  )

  # the reference group is in `stat_1`, so it can be moved as in the examples
  tbl_moved <- tbl |>
    gtsummary::modify_table_body(
      ~ dplyr::relocate(.x, "stat_1", .after = dplyr::last_col())
    )
  expect_equal(
    names(as.data.frame(tbl_moved)),
    c("Characteristic", "Xanomeline Low Dose", "Xanomeline High Dose", "Placebo")
  )
})


test_that("tbl_ancova() works with denominator", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      denominator = cards::ADSL
    )
  )

  expect_s3_class(tbl, "tbl_ancova")

  # header Ns come from ADSL, not from the analysis data
  adsl_n <- cards::ADSL |>
    dplyr::count(TRTA)
  headers <- tbl$table_styling$header |>
    dplyr::filter(grepl("^stat_", .data$column))
  for (i in seq_len(nrow(adsl_n))) {
    matching_header <- headers$label[grepl(adsl_n$TRTA[i], headers$label, fixed = TRUE)]
    expect_true(
      length(matching_header) == 1 && grepl(paste0("N = ", adsl_n$n[i]), matching_header),
      label = paste("Header for", adsl_n$TRTA[i], "should show N =", adsl_n$n[i])
    )
  }

  expect_snapshot(as.data.frame(tbl))
})


test_that("tbl_ancova() ignores denominator groups not in the data", {
  adsl_extra <- cards::ADSL |>
    dplyr::bind_rows(dplyr::tibble(USUBJID = "SF-01", TRTA = "Screen Failure"))

  tbl <- tbl_ancova(
    data = df_ancova,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo",
    denominator = adsl_extra
  )
  expect_equal(
    names(as.data.frame(tbl)),
    c(
      "Characteristic", "Placebo  \n(N = 86)",
      "Xanomeline High Dose  \n(N = 84)", "Xanomeline Low Dose  \n(N = 84)"
    )
  )
})


test_that("tbl_ancova() denominator headers align when ref_group is not alphabetically first", {
  withr::local_options(list(width = 200))

  # Arms where the reference group ("B: Placebo") sorts after "A: Drug X"
  df_alpha <- df_ancova |>
    dplyr::mutate(ARM = dplyr::case_when(
      TRTA == "Placebo" ~ "B: Placebo",
      TRTA == "Xanomeline High Dose" ~ "A: Drug X",
      TRTA == "Xanomeline Low Dose" ~ "C: Combination"
    ))
  adsl_alpha <- cards::ADSL |>
    dplyr::mutate(ARM = dplyr::case_when(
      TRTA == "Placebo" ~ "B: Placebo",
      TRTA == "Xanomeline High Dose" ~ "A: Drug X",
      TRTA == "Xanomeline Low Dose" ~ "C: Combination"
    ))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_alpha,
      formula = CHG ~ ARM + BASE,
      by = ARM,
      ref_group = "B: Placebo",
      denominator = adsl_alpha
    )
  )

  # verify each column header matches its data:
  # the reference group column must show blank contrast rows
  headers <- tbl$table_styling$header |>
    dplyr::filter(grepl("^stat_", .data$column))
  ref_col <- headers$column[grepl("B: Placebo", headers$label)]

  diff_row <- tbl$table_body |>
    dplyr::filter(.data$label == "Difference in Adjusted Means")
  # reference column must be blank

  expect_equal(diff_row[[ref_col]], "")
  # non-reference columns must have numeric values
  non_ref_cols <- setdiff(headers$column, ref_col)
  for (col in non_ref_cols) {
    expect_false(diff_row[[col]] == "", label = paste("column", col, "should not be blank"))
  }
})

test_that("tbl_ancova() works with conf.level = 0.90", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      conf.level = 0.90
    )
  )

  # CI label reflects 90%
  labels <- tbl$table_body$label[tbl$table_body$row_type == "level"]
  expect_true(any(grepl("90%", labels)))

  # a confidence level with decimals keeps them in the label
  tbl <- tbl_ancova(
    data = df_ancova,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo",
    conf.level = 0.975
  )
  expect_true("97.5% CI for Difference in Adjusted Means" %in% tbl$table_body$label)
})


test_that("tbl_ancova() formats p-values below 0.0001", {
  df_strong <- df_ancova |>
    dplyr::mutate(CHG = .data$CHG + ifelse(.data$TRTA == "Placebo", 0, 25))

  tbl <- tbl_ancova(
    data = df_strong,
    formula = CHG ~ TRTA + BASE,
    by = TRTA,
    ref_group = "Placebo"
  )
  p_row <- tbl$table_body |>
    dplyr::filter(.data$label == "P-value")
  expect_equal(c(p_row$stat_2, p_row$stat_3), c("<0.0001", "<0.0001"))
})


test_that("tbl_ancova() keeps a group with no observations used in the model", {
  withr::local_options(list(width = 200))

  df_missing <- df_ancova |>
    dplyr::mutate(CHG = replace(.data$CHG, .data$TRTA == "Xanomeline Low Dose", NA))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_missing,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo"
    )
  )
  expect_snapshot(as.data.frame(tbl))
})


test_that("tbl_ancova() errors on invalid ref_group", {
  expect_snapshot(
    tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "NonexistentArm"
    ),
    error = TRUE
  )
})


test_that("tbl_ancova() errors when the reference group has no observations used in the model", {
  df_missing <- df_ancova |>
    dplyr::mutate(CHG = replace(.data$CHG, .data$TRTA == "Placebo", NA))

  expect_snapshot(
    tbl_ancova(
      data = df_missing,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo"
    ),
    error = TRUE
  )
})


test_that("tbl_ancova() errors when `by` is not in the formula", {
  expect_snapshot(
    tbl_ancova(
      data = df_ancova,
      formula = CHG ~ BASE,
      by = TRTA,
      ref_group = "Placebo"
    ),
    error = TRUE
  )
})


test_that("tbl_ancova() errors when `denominator` has no `by` column", {
  expect_snapshot(
    tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      denominator = dplyr::select(cards::ADSL, "USUBJID")
    ),
    error = TRUE
  )
})


test_that("tbl_ancova() works with custom label", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      label = "Sodium (mmol/L)"
    )
  )

  expect_s3_class(tbl, "tbl_ancova")

  # the custom label appears in the table body instead of the variable name
  top_label <- tbl$table_body$label[tbl$table_body$row_type == "label"]
  expect_true("Sodium (mmol/L)" %in% top_label)
  expect_false("CHG" %in% top_label)
  expect_false("Change from Baseline" %in% top_label)

  expect_snapshot(as.data.frame(tbl))
})

test_that("tbl_ancova() errors on non-string label", {
  expect_snapshot(
    tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      label = 123
    ),
    error = TRUE
  )
})


test_that("tbl_ancova() works with Dunnett adjustment", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA + BASE,
      by = TRTA,
      ref_group = "Placebo",
      adjust = "dunnett"
    )
  )

  expect_s3_class(tbl, "tbl_ancova")
  expect_equal(attr(tbl, "adjust"), "dunnett")
  expect_equal(attr(tbl, "by"), "TRTA")
  expect_equal(attr(tbl, "ref_group"), "Placebo")
  expect_equal(attr(tbl, "conf.level"), 0.95)

  expect_snapshot(as.data.frame(tbl))
})


test_that("tbl_ancova() works without covariates", {
  withr::local_options(list(width = 200))

  expect_silent(
    tbl <- tbl_ancova(
      data = df_ancova,
      formula = CHG ~ TRTA,
      by = TRTA,
      ref_group = "Placebo"
    )
  )

  expect_s3_class(tbl, "tbl_ancova")

  # verify labels are present even without covariates
  labels <- tbl$table_body$label[tbl$table_body$row_type == "level"]
  expect_true("Adjusted Mean" %in% labels)
  expect_true("Difference in Adjusted Means" %in% labels)

  expect_snapshot(as.data.frame(tbl))
})
