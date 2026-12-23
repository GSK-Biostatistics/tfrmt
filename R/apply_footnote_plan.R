#' Apply Footnote Plan
#'
#' @param gt gt object  to potentially add a footnote to
#' @param tfrmt tfrmt object
#' @param footnote_loc list containing footnote location
#' @param call environment of the calling function, used to surface warnings
#'
#' @return gt object
#' @noRd
apply_footnote_plan <- function(
    gt,
    tfrmt,
    footnote_loc,
    call = rlang::caller_env()
) {
    if (is.null(tfrmt$footnote_plan)) {
        gt
    } else {
        for (i in seq_along(tfrmt$footnote_plan$struct_list)) {
            gt <- gt %>%
                apply_general_footnote(footnote_loc[[i]]) %>%
                apply_cells_column_labels(footnote_loc[[i]]) %>%
                apply_cells_column_spanners(footnote_loc[[i]], call = call) %>%
                apply_cells_stub(tfrmt, footnote_loc[[i]]) %>%
                apply_cells_row_groups(tfrmt, footnote_loc[[i]]) %>%
                apply_cells_body(footnote_loc[[i]])
        }
        gt %>%
            gt::opt_footnote_marks(
                marks = tfrmt$footnote_plan$marks
            ) %>%
            gt::tab_options(
                footnotes.order = tfrmt$footnote_plan$order
            )
    }
}


#' Apply footnote
#'
#' @param gt gt object  to potentially add a footnote to
#' @param loc  list containing footnote text
#'
#' @return gt object
#' @noRd
apply_general_footnote <- function(gt, loc) {
    if (length(loc$row) == 0 && length(loc$col) == 0) {
        gt <- gt %>%
            gt::tab_footnote(
                footnote = loc$note
            )
    }
    gt
}

#' Apply Cells Column Labels
#'
#' @param gt gt object to potentially add a footnote to
#' @param loc list containing location of footnote and footnote text
#'
#'
#' @return gt object
#' @noRd
apply_cells_column_labels <- function(gt, loc) {
    # check row is empty - therefore a column footnote, and not a spanning column

    if (is.null(loc$row) && !loc$spanning) {
        gt <- gt %>%
            gt::tab_footnote(
                footnote = loc$note,
                locations = gt::cells_column_labels(
                    columns = loc$col
                )
            )
    }
    gt
}


#' Apply Cells Column Spanners
#'
#' @param gt gt object to potentially add a footnote to
#' @param loc list containing location of footnote and footnote text
#' @param call environment of the calling function, used to surface warnings
#'
#' @return gt object
#' @noRd
apply_cells_column_spanners <- function(gt, loc, call = rlang::caller_env()) {
    # check row is empty - therefore a column footnote
    if (!is.null(loc) && is.null(loc$row) && loc$spanning) {
        # rebuild the spanners (and their ids) from the column names, as
        # format_gt_column_labels() did
        spanners <- spanner_runs(names(gt[["_data"]]))
        # spanners with the footnote's label, at the footnote's level, over a
        # column its column_val selects (e.g. only the "95 % CI" under
        # "Group 1" when the footnote names that group)
        is_target <- spanners$level == loc$span_level &
            spanners$label %in% loc$col &
            purrr::map_lgl(spanners$set, ~ any(.x %in% loc$span_cols))
        if (!any(is_target)) {
            cli::cli_warn(
                "No spanning column label found for the footnote \"{loc$note}\", so it was not added.",
                call = call
            )
            return(gt)
        }
        gt <- gt %>%
            gt::tab_footnote(
                footnote = loc$note,
                locations = gt::cells_column_spanners(
                    spanners = spanners$id[is_target]
                )
            )
    }
    gt
}


#' Apply Cells Stub
#'
#' @param gt gt object to potentially add a footnote to
#' @param tfrmt tfrmt object
#' @param loc list containing location of footnote and footnote text
#'
#' @return gt object
#' @noRd
apply_cells_stub <- function(gt, tfrmt, loc) {
    if (length(loc$col) > 0) {
        in_stub <- (
            #column row grp label (all stubs)
            (!is.null(tfrmt$row_grp_plan) &&
                tfrmt$row_grp_plan$label_loc$location == "column") &&
                all(
                    loc$col %in%
                        purrr::map_chr(
                            c(tfrmt$group, tfrmt$label),
                            rlang::as_label
                        )
                ) ||
                # in the label
                (all(loc$col == rlang::as_label(tfrmt$label)))
        )

        if (in_stub) {
            gt <- gt %>%
                gt::tab_footnote(
                    footnote = loc$note,
                    locations = gt::cells_stub(
                        rows = loc$row,
                        columns = loc$col
                    )
                )
        }
    }
    gt
}


#' Apply Cells Row Groups
#'
#' @param gt gt object to potentially add a footnote to
#' @param tfrmt tfrmt object
#' @param loc list containing location of footnote and footnote text
#'
#' @return gt object
#' @noRd
apply_cells_row_groups <- function(gt, tfrmt, loc) {
    if (length(loc$col) > 0) {
        if (all(loc$col %in% purrr::map_chr(tfrmt$group, rlang::as_label))) {
            gt <- gt %>%
                gt::tab_footnote(
                    footnote = loc$note,
                    locations = gt::cells_row_groups(
                        groups = loc$row
                    )
                )
        }
    }
    gt
}


#' Apply Cells Body
#'
#' @param gt gt object to potentially add a footnote to
#' @param loc list containing location of footnote and footnote text
#'
#' @return gt object
#' @noRd
apply_cells_body <- function(gt, loc) {
    if (!is.null(loc$col) && !is.null(loc$row)) {
        gt <- gt %>%
            gt::tab_footnote(
                footnote = loc$note,
                locations = gt::cells_body(
                    columns = loc$col,
                    rows = loc$row
                )
            )
    }
    gt
}
