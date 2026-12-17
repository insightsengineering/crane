# tbl_survfit_quantiles() works

    Code
      as.data.frame(tbl)
    Output
                        Placebo  \n(N = 86) Xanomeline High Dose  \n(N = 84) Xanomeline Low Dose  \n(N = 84)
      1   Time to event                <NA>                             <NA>                            <NA>
      2          Median                  NE                             36.0                            33.0
      3          95% CI            (NE, NE)                     (24.0, 46.0)                    (27.0, 48.0)
      4 25% and 75%-ile            70.0, NE                       14.0, 58.0                      19.0, 80.0
      5           Range       1.0 to 198.0*                    1.0 to 189.0*                   1.0 to 190.0*

---

    Code
      as.data.frame(tbl_str)
    Output
                        Drug A  \n(N = 98) Drug B  \n(N = 102)
      1   Time to event               <NA>                <NA>
      2          Median               23.5                21.2
      3          95% CI         (20.9, NE)          (18.0, NE)
      4 25% and 75%-ile           17.4, NE            14.5, NE
      5           Range       3.5 to 24.0*        5.3 to 24.0*

---

    Code
      as.data.frame(tbl_expr)
    Output
                        Drug A  \n(N = 98) Drug B  \n(N = 102)
      1   Time to event               <NA>                <NA>
      2          Median               23.5                21.2
      3          95% CI         (20.9, NE)          (18.0, NE)
      4 25% and 75%-ile           17.4, NE            14.5, NE
      5           Range       3.5 to 24.0*        5.3 to 24.0*

---

    Code
      as.data.frame(tbl)
    Output
                        Overall  \n(N = 254)
      1   Time to event                 <NA>
      2          Median                 51.0
      3          90% CI         (46.0, 68.0)
      4 25% and 75%-ile             22.0, NE
      5           Range        1.0 to 198.0*

# tbl_survfit_quantiles(by) messaging

    Code
      tbl_survfit_quantiles(data = cards::ADTTE, by = everything())
    Condition
      Error in `tbl_survfit_quantiles()`:
      ! The `by` argument must be empty or a single stratifying variable name.

---

    Code
      tbl_survfit_quantiles(data = dplyr::rename(gtsummary::trial, time = trt), by = "time", y = "survival::Surv(ttdeath, death)")
    Condition
      Error in `tbl_survfit_quantiles()`:
      ! The `by` column cannot be named "time".

# tbl_survfit_quantiles(estimate_fun)

    Code
      as.data.frame(tbl_survfit_quantiles(data = cards::ADTTE, by = "TRTA", estimate_fun = label_roche_number(digits = 3, na = NA_character_)))
    Output
                        Placebo  \n(N = 86) Xanomeline High Dose  \n(N = 84) Xanomeline Low Dose  \n(N = 84)
      1   Time to event                <NA>                             <NA>                            <NA>
      2          Median                  NA                           36.000                          33.000
      3          95% CI            (NA, NA)                 (24.000, 46.000)                (27.000, 48.000)
      4 25% and 75%-ile          70.000, NA                   14.000, 58.000                  19.000, 80.000
      5           Range   1.000 to 198.000*                1.000 to 189.000*               1.000 to 190.000*

# add_overall.tbl_survfit_quantiles() works

    Code
      as.data.frame(add_overall(tbl_survfit_quantiles(data = cards::ADTTE, by = "TRTA"), last = TRUE, col_label = "**All Participants**  \nN = {n}"))
    Output
                        Placebo  \n(N = 86) Xanomeline High Dose  \n(N = 84) Xanomeline Low Dose  \n(N = 84) All Participants  \nN = 254
      1   Time to event                <NA>                             <NA>                            <NA>                        <NA>
      2          Median                  NE                             36.0                            33.0                        51.0
      3          95% CI            (NE, NE)                     (24.0, 46.0)                    (27.0, 48.0)                (43.0, 70.0)
      4 25% and 75%-ile            70.0, NE                       14.0, 58.0                      19.0, 80.0                    22.0, NE
      5           Range       1.0 to 198.0*                    1.0 to 189.0*                   1.0 to 190.0*               1.0 to 198.0*

# tbl_survfit_quantiles() shows NE for quantiles SAS PROC LIFETEST cannot estimate

    Code
      as.data.frame(tbl)
    Output
                          A  \n(N = 4) B  \n(N = 4)
      1   Time to event           <NA>         <NA>
      2          Median             NE          6.5
      3          95% CI     (10.0, NE)    (5.0, NE)
      4 25% and 75%-ile       48.5, NE     5.5, 7.5
      5           Range 10.0 to 118.0*   5.0 to 8.0

