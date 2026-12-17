# tbl_listing() works with default values

    Code
      tbl_listing(tld)$table_body
    Output
      # A tibble: 8 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 Drug B    49  0.157 T2   
      3 Drug A    NA  2.07  T3   
      4 Drug A    78  0.175 T3   
      5 Drug B    34  0.205 T3   
      6 Drug B    63  0.06  T3   
      7 Drug A    47  0.266 T2   
      8 Drug A    52  0.719 T2   

# tbl_listing(add_blanks_rows) works with standard values

    Code
      dplyr::slice_head(out$table_body, n = 5)
    Output
      # A tibble: 5 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 <NA>      NA NA     <NA> 
      3 Drug B    49  0.157 T2   
      4 <NA>      NA NA     <NA> 
      5 Drug A    NA  2.07  T3   

# tbl_listing(split_by_rows) works with standard values

    Code
      out[[2]]$table_body
    Output
      # A tibble: 1 x 5
        trt      age marker stage row_number
        <chr>  <dbl>  <dbl> <fct>      <int>
      1 Drug A    NA   2.07 T3             3

# tbl_listing(split_by_rows, add_blank_rows) works with standard values

    Code
      dplyr::slice_head(out[[3]]$table_body, n = 4)
    Output
      # A tibble: 4 x 5
        trt      age marker stage row_number
        <chr>  <dbl>  <dbl> <fct>      <int>
      1 Drug A    78  0.175 T3             4
      2 Drug B    34  0.205 T3             5
      3 Drug B    63  0.06  T3             6
      4 <NA>      NA NA     <NA>          NA

# tbl_listing(split_by_columns) works with standard values

    Code
      dplyr::slice_head(out[[2]]$table_body, n = 4)
    Output
      # A tibble: 4 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 <NA>      49  0.157 T2   
      3 Drug A    NA  2.07  T3   
      4 <NA>      78  0.175 T3   

# tbl_listing(split_by_rows + split_by_columns) works with standard values

    Code
      out[[4]]$table_body
    Output
      # A tibble: 5 x 5
        trt      age marker stage row_number
        <chr>  <dbl>  <dbl> <fct>      <int>
      1 Drug A    NA  2.07  T3             3
      2 Drug A    78  0.175 T3             4
      3 <NA>      NA NA     <NA>          NA
      4 Drug B    34  0.205 T3             5
      5 Drug B    63  0.06  T3             6

# remove_duplicate_keys() works with standard values

    Code
      w_duplicated_keys$table_body[seq(3), ]
    Output
      # A tibble: 3 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 <NA>      49  0.157 T2   
      3 Drug A    NA  2.07  T3   

---

    Code
      wo_duplicated_keys$table_body[seq(3), ]
    Output
      # A tibble: 3 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 Drug B    49  0.157 T2   
      3 Drug A    NA  2.07  T3   

# remove_duplicate_keys() works with unique and duplicated values

    Code
      w_duplicated_keys$table_body[seq(4), ]
    Output
      # A tibble: 4 x 4
        trt      age marker stage
        <chr>  <dbl>  <dbl> <fct>
      1 Drug B     9  1.11  T2   
      2 <NA>      49  0.157 T2   
      3 Drug A    NA  2.07  T3   
      4 <NA>      78  0.175 T3   

# remove_duplicate_keys() cascades across key hierarchy

    Code
      out$table_body
    Output
        subject visit result
      1      S1    BL      1
      2    <NA>    W1      2
      3      S2    BL      3
      4    <NA>    W1      4

