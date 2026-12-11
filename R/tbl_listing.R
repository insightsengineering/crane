#' Create listings from a data frame
#'
#' This function creates a listing from a data frame. Common uses
#' rely on few pre-processing steps, such as ensuring unique values in key columns or split
#' by rows or columns. They are described in the note section.
#'
#' @param data (`data.frame`)\cr
#'   a data frame containing the data to be displayed in the listing.
#' @param split_by_rows,split_by_columns,add_blank_rows (named `list`)\cr
#'   - `split_by_rows`: Named list of arguments that are passed to `gtsummary::tbl_split_by_rows()`.
#'   - `split_by_columns`: Named list of arguments that are passed to `gtsummary::tbl_split_by_columns()`.
#'   - `add_blank_rows`: Named list of arguments that are passed to `crane::add_blank_rows()`.
#'     `add_blank_rows()` is applied after table splitting and applied to each table individually.
#'
#'  _Variable names passed in these named lists must be character vectors; tidyselect/unquoted syntax is not accepted._
#'
#' @param x (`tbl_listing` or `list`)\cr
#'   a `tbl_listing` object or a list of `tbl_listing` objects.
#' @param keys ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   columns to highlight for duplicate values. If `NULL`, nothing is done.
#' @param value (`string`)\cr
#'   string to use for blank values. Defaults to `NA`. It should not be changed.
#'
#' @name tbl_listing
#' @seealso [modify_split_caption()] to label each page of a split table and
#'   hide the redundant split column.
#' @note
#' Common pre-processing steps for the data frame that may be common:
#'  * Unique values - this should be enforced in pre-processing by users.
#'  * `NA` values - they are not printed by default in `{gtsummary}`. You can make them explicit if
#'    they need to be displayed in the listing. See example 3.
#'  * Sorting key columns and moving them to the front. See the examples pre-processing.
#'
#'  ## Splitting the listing
#'  * Split by rows - you can split the data frame by rows by using `split_by_rows` parameter. You can use the same
#'    parameters used in [gtsummary::tbl_split_by_rows()]. See example 4.
#'  * Split by columns - you can split the data frame by columns by using `split_by_columns` parameter. Use the same
#'    parameters from [gtsummary::tbl_split_by_rows()]. See example 5.
#' @returns A table listing of class "tbl_listing".
#' @examplesIf crane:::is_pkg_installed("labelled")
#' # Load the trial dataset
#' trial_data <- trial |>
#'   dplyr::select(trt, age, marker, stage) |>
#'   dplyr::filter(stage %in% c("T2", "T3")) |>
#'   dplyr::slice_head(n = 2, by = c(trt, stage)) |> # downsampling
#'   dplyr::arrange(trt, stage) |> # key columns should be sorted
#'   dplyr::relocate(trt, stage) # key columns should be first
#'
#' # Example 1 --------------------------------
#' out <- tbl_listing(trial_data)
#' out
#' out |> remove_duplicate_keys(keys = "trt")
#'
#' # Example 2 --------------------------------
#' # make NAs explicit
#' trial_data_na <- trial_data |>
#'   mutate(across(everything(), ~ tidyr::replace_na(labelled::to_character(.), "-")))
#' tbl_listing(trial_data_na)
#'
#' # Example 3 --------------------------------
#' # Add blank rows for first key column
#' lst <- tbl_listing(trial_data_na, add_blank_rows = list(variable_level = "trt"))
#' lst
#'
#' # Can add them also manually in post-processing
#' lst |> add_blank_rows(row_numbers = seq(2))
#'
#' # Example 4 --------------------------------
#' # Split by rows
#' list_lst <- tbl_listing(trial_data, split_by_rows = list(row_numbers = c(2, 3, 4)))
#' list_lst[[2]]
#'
#' # Example 5 --------------------------------
#' # Split by columns
#' show_header_names(lst)
#' grps <- list(c("trt", "stage", "age"), c("trt", "stage", "marker"))
#' list_lst <- tbl_listing(trial_data, split_by_columns = list(groups = grps))
#' list_lst[[2]]
#'
#' # Example 6 --------------------------------
#' # Split by rows and columns
#' list_lst <- tbl_listing(trial_data,
#'   split_by_rows = list(row_numbers = c(2, 3, 4)), split_by_columns = list(groups = grps)
#' )
#' length(list_lst) # 8 tables are flatten out
#' list_lst[[2]]
#'
#' # Example 7 --------------------------------
#' # Hide duplicate columns in post-processing
#' out <- list_lst |>
#'   remove_duplicate_keys(keys = c("trt", "stage"))
#' out[[2]]
#'
#' # Example 8 --------------------------------
#' # Label each split page and hide the redundant split column
#' by_stage <- tbl_listing(trial_data, split_by_rows = list(variable_level = "stage")) |>
#'   modify_split_caption(spl_col = "stage", pattern = "Stage: {spl_level}")
#' by_stage[[1]]
NULL

#' @export
#' @rdname tbl_listing
tbl_listing <- function(data,
                        split_by_rows = list(),
                        split_by_columns = list(),
                        add_blank_rows = list()) {
  set_cli_abort_call()

  # Checks -----------------------------------
  check_not_missing(data)
  check_data_frame(data)

  # Process arguments ------------------------
  tbl_listing_inputs <- as.list(environment())

  # Build the listing ----------------------------------------------------------
  x <- gtsummary::as_gtsummary(data)
  x$inputs <- tbl_listing_inputs

  # add class and attributes ---------------------------------------------------
  x <- structure(
    x,
    class = c("tbl_listing", "gtsummary")
  )

  # Split it if requested ------------------------------------------------------
  if (!is_empty(split_by_rows)) {
    x <- exec(gtsummary::tbl_split_by_rows, x = x, !!!split_by_rows)
  }
  if (!is_empty(split_by_columns)) {
    x <- exec(gtsummary::tbl_split_by_columns, x = x, !!!split_by_columns)
  }

  # Add blank rows, if requested -----------------------------------------------
  if (!is_empty(add_blank_rows)) {
    if (inherits(x, "list")) {
      x <- x |>
        lapply(FUN = \(.x) exec("add_blank_rows", x = .x, !!!add_blank_rows)) |>
        structure(class = class(x))
    } else {
      x <- exec("add_blank_rows", x = x, !!!add_blank_rows)
    }
  }

  # Return the listing ---------------------------------------------------------
  x
}

#' @details
#' `remove_duplicate_keys()` blanks out repeated values in the given key columns
#' of a `tbl_listing`, so a key label is printed only on its first row within a
#' run of identical values. This reduces visual clutter in listings where a key (e.g. subject
#' or treatment) spans many consecutive rows. When applied to a split table (a
#' list of `tbl_listing` objects) it is mapped over each element while keeping
#' the list's class and attributes.
#'
#' @export
#' @rdname tbl_listing
remove_duplicate_keys <- function(x, keys = NULL, value = NA) {
  if (is.list(x) && inherits(x[[1]], "gtsummary")) {
    # Assign back in place so the list keeps its class and attributes (e.g. a
    # `tbl_split` stays a `tbl_split`); `map()` alone would drop them.
    x[] <- map(x, remove_duplicate_keys, keys = {{ keys }}, value = value)
    return(x)
  }

  # Checks -----------------------------------
  cards::process_selectors(x$table_body, keys = {{ keys }})
  check_scalar(value)

  # Cascade: show a child key whenever its own value or any parent key changes.
  parent_changed <- rep(FALSE, nrow(x$table_body))

  for (kcol in keys) {
    if (anyDuplicated(x$table_body[kcol]) > 0L) {
      tmp_label_attr <- attr(x$table_body[[kcol]], "label") # not losing the label attribute
      kcol_vec <- as.character(x$table_body[[kcol]])
      attr(kcol_vec, "label") <- tmp_label_attr
      cur_key <- paste0("", kcol_vec) # used to force into a character vector
      own_changed <- c(TRUE, utils::tail(cur_key, -1) != utils::head(cur_key, -1))
      disp <- own_changed | parent_changed
      kcol_vec[!disp] <- value
      x$table_body[[kcol]] <- kcol_vec
      parent_changed <- parent_changed | own_changed
    }
  }

  x
}
