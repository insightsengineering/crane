skip_on_cran()

test_that("tbl_roche_subgroups(time_to_event=NULL) works", {
  expect_error(
    tbl <- trial |>
      tbl_roche_subgroups(
        subgroups = c("grade", "stage"),
        rsp = "response",
        by = "trt",
        ~ glm(response ~ trt, data = .x) |>
          gtsummary::tbl_regression(
            show_single_row = trt,
            exponentiate = TRUE
          )
      ),
    NA
  )

  expect_snapshot(
    tbl$table_body |>
      dplyr::select(
        dplyr::starts_with("label"),
        dplyr::starts_with("stat"),
        dplyr::starts_with("estimate"),
        dplyr::starts_with("ci"),
        dplyr::starts_with("p.value")
      ) |>
      dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), ~ round(.x, digits = 3)))
  )
})

test_that("tbl_roche_subgroups(time_to_event) works", {
  set.seed(3210)
  df_adtte <- data.frame(
    time = rexp(10, rate = 0.1),
    status = sample(c(0, 1), 10, replace = TRUE),
    arm = sample(c("Arm A", "Arm B"), 10, replace = TRUE),
    grade = sample(c("I", "II"), 10, replace = TRUE),
    strata = sample(c("1", "2"), 10, replace = TRUE)
  ) |>
    mutate(arm = relevel(factor(arm), ref = "Arm A"))

  expect_error(
    tbl <- df_adtte |>
      tbl_roche_subgroups(
        rsp = status,
        by = arm,
        time_to_event = time,
        subgroups = c(grade, strata),
        # Build a dummy table that inherits the correct row structure
        .tbl_fun = ~ gtsummary::tbl_summary(data.frame(1))
      ),
    NA
  )

  # each arm shows its own n, not both N statistics of the combined ARD (#292)
  expect_equal(
    unlist(tbl$table_body[1, c("stat_1_1_2", "stat_1_2_2")], use.names = FALSE),
    as.character(as.vector(table(df_adtte$arm)))
  )

  expect_snapshot(
    tbl$table_body |>
      dplyr::select(
        dplyr::starts_with("label"),
        dplyr::starts_with("stat")
      )
  )
})

test_that("tbl_roche_subgroups(time_to_event) shows the Kaplan-Meier median as SAS PROC LIFETEST (#350)", {
  # Arm A: the curve is exactly 0.5 between two events in all participants (20 to 87)
  # and in grade I (3 to 20), so the median is the midpoint; in grade II it stays at 0.5
  # after the event at 87 until the last (censored) time, so the median cannot be
  # estimated (survival's quantile() gives 102.5). Arm B: grade I does not reach 0.5.
  df <- data.frame(
    time = c(1, 2, 3, 20, 10, 87, 100, 118, 5, 20, 30, 40, 5, 6, 7, 8),
    status = c(0, 0, 1, 1, 1, 1, 0, 0, 1, 0, 0, 0, 1, 1, 1, 1),
    arm = rep(c("A", "B"), each = 8),
    grade = rep(rep(c("I", "II"), each = 4), 2)
  )
  tbl <- tbl_roche_subgroups(
    df,
    rsp = status,
    by = arm,
    time_to_event = time,
    subgroups = grade,
    .tbl_fun = ~ gtsummary::tbl_summary(data.frame(1))
  )
  rows <- dplyr::filter(tbl$table_body, !is.na(.data$stat_1_1_2))

  expect_equal(rows$stat_3_1_2, c("53.5", "11.5", "NE"))
  expect_equal(rows$stat_3_2_2, c("7.5", "NE", "6.5"))
  expect_snapshot(
    rows |>
      dplyr::select(
        "label_1", "stat_0_1",
        "stat_1_1_2", "stat_2_1_2", "stat_3_1_2",
        "stat_1_2_2", "stat_2_2_2", "stat_3_2_2"
      ) |>
      as.data.frame()
  )
})
