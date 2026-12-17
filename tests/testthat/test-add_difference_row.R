skip_if_pkg_not_installed(c("survival", "withr"))

tbl <-
  tbl_survfit_times(
    data = cards::ADTTE,
    by = TRTA,
    times = c(60, 120)
  )

test_that("add_difference_row.tbl_survfit_times() works", {
  withr::local_options(list(width = 200))
  expect_silent(
    tbl1 <- tbl |>
      add_difference_row(reference = "Placebo")
  )
  expect_snapshot(as.data.frame(tbl1))

  # works with different reference column
  expect_silent(
    tbl2 <- tbl |>
      add_difference_row(reference = "Xanomeline Low Dose")
  )
  expect_equal(
    as.data.frame(tbl2) |> names(),
    c("", "Xanomeline Low Dose  \n(N = 84)", "Placebo  \n(N = 86)", "Xanomeline High Dose  \n(N = 84)")
  )

  # works with custom statistics/formats
  expect_silent(
    tbl3 <- tbl |>
      add_difference_row(
        reference = "Placebo",
        statistic = c("{estimate} ({std.error})", "{statistic} (p = {p.value})"),
        pvalue_fun = label_style_pvalue(digits = 3),
        estimate_fun = label_roche_number(digits = 1, scale = 100)
      )
  )
  expect_snapshot(as.data.frame(tbl3))

  # no error if overall column is present
  expect_silent(
    tbl4 <- tbl |>
      add_overall(last = TRUE) |>
      add_difference_row(reference = "Xanomeline High Dose")
  )
  expect_equal(
    as.data.frame(tbl4) |> names(),
    c("", "Xanomeline High Dose  \n(N = 84)", "Placebo  \n(N = 86)", "Xanomeline Low Dose  \n(N = 84)", "All Participants  \nN = 254")
  )
})

test_that("add_difference_row.tbl_survfit_times() reports the group minus the reference (#174)", {
  # event-free rates at day 10: control 45.0%, treatment 68.6%, so the difference is +23.57
  df <- data.frame(
    AVAL = c(1, 3, 4, 6, 8, 9, 12, 15, 2, 5, 7, 10, 11, 14, 16, 18),
    status = c(1, 1, 0, 1, 1, 0, 1, 0, 0, 1, 0, 1, 0, 1, 0, 0),
    arm = rep(c("Control", "Treatment"), each = 8)
  )
  tbl <- tbl_survfit_times(df, times = 10, y = "survival::Surv(AVAL, status)", by = "arm") |>
    add_difference_row(reference = "Control")

  expect_equal(
    tbl$table_body$stat_2[tbl$table_body$row_type == "difference_row"],
    c("23.57", "(-28.34, 75.48)", "0.3735")
  )
  # the confidence limits keep their labels in the ARD
  ard <- dplyr::bind_rows(unlist(gtsummary::gather_ard(tbl)$add_difference_row, recursive = FALSE))
  ard_ci <- ard[ard$stat_name %in% c("conf.low", "conf.high"), ]
  expect_equal(
    stats::setNames(ard_ci$stat_label, ard_ci$stat_name)[c("conf.low", "conf.high")],
    c(conf.low = "CI Lower Bound", conf.high = "CI Upper Bound")
  )
})

test_that("add_difference_row.tbl_survfit_times() error messaging works", {
  withr::local_options(list(width = 200))

  expect_snapshot(
    error = TRUE,
    tbl_survfit_times(
      data = cards::ADTTE,
      times = c(30, 60)
    ) |>
      add_difference_row("Placebo")
  )

  expect_snapshot(
    error = TRUE,
    tbl_survfit_times(
      data = cards::ADTTE,
      by = TRTA,
      times = c(30, 60)
    ) |>
      add_difference_row("No Treatment")
  )
})
