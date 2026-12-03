#' Apply formatting to dataset
#'
#' @param .data Data to apply the tfrmt to
#' @param tfrmt tfrmt object to apply to the data
#' @param mock Logical value is this is for a mock or not. By default `FALSE`
#'
#' @return formatted tibble
#' @noRd
apply_tfrmt <- function(.data, tfrmt, mock = FALSE) {
    # TODO add a call argument and pass it down to the check_ functions
    # TODO check .data?
    check_tfrmt(tfrmt)
    rlang::check_bool(mock)

    validate_cols_match(.data, tfrmt, mock)

    tbl_dat <- .data %>%
        remove_big_ns(
            param = tfrmt$param,
            big_n_structure = tfrmt$big_n
        ) %>%
        apply_table_frmt_plan(
            .data = .,
            table_frmt_plan = tfrmt$body_plan,
            group = tfrmt$group,
            label = tfrmt$label,
            param = tfrmt$param,
            value = tfrmt$value,
            column = tfrmt$column,
            mock = mock
        )

    # check if order vars are causing rows to print over 2 lines
    check_order_vars(tbl_dat, tfrmt)

    big_n_df <- get_big_ns(
        .data,
        param = tfrmt$param,
        value = tfrmt$value,
        columns = tfrmt$column,
        big_n_structure = tfrmt$big_n,
        mock = mock
    )

    tbl_dat_wide <- tbl_dat %>%
        pivot_wider_tfrmt(tfrmt, mock) %>%
        # arrange if sorting cols are applied
        tentative_process(
            arrange_enquo,
            tfrmt$sorting_cols,
            fail_desc = "Unable to arrange dataset"
        )

    if (is.null(tfrmt$row_grp_plan$label_loc)) {
        tfrmt$row_grp_plan$label_loc <- element_row_grp_loc(
            location = "indented"
        )
    }

    tbl_dat_wide_processed <- tbl_dat_wide %>%
        #Apply row group structures defined in row_grp_plan
        tentative_process(
            apply_row_grp_struct,
            tfrmt$row_grp_plan$struct_list,
            tfrmt$group,
            tfrmt$label,
            fail_desc = "Unable to apply row group structure"
        ) %>%
        tentative_process(
            apply_page_plan,
            tfrmt$page_plan,
            tfrmt$group,
            tfrmt$label,
            tfrmt$row_grp_plan$label_loc$location,
            length(row_grp_loc_column_grps(
                tfrmt$row_grp_plan$label_loc,
                tfrmt$group
            ))
        )

    # if big_n is to be by page, check that the big N's match the # of tables,
    # with the right groups
    check_big_n_page(big_n_df, tbl_dat_wide_processed, tfrmt)

    # Results of col plan
    col_plan_vars <- tentative_process(
        names(tbl_dat_wide),
        create_col_order,
        cp = tfrmt$col_plan,
        columns = tfrmt$column,
        fail_desc = "Unable to create dataset subset vars"
    ) %>%
        as_vars()

    # just the stub
    stub_header <- create_stub_head(
        col_plan_vars,
        tfrmt$group,
        tfrmt$label,
        tfrmt$row_grp_plan$label_loc$location,
        column_grps = row_grp_loc_column_grps(
            tfrmt$row_grp_plan$label_loc,
            tfrmt$group
        )
    )

    # apply remaining processing to single table or map over list of tables (paginated)
    apply_tfrmt_subtable_mapper(
        tfrmt,
        tbl_dat_wide_processed,
        col_plan_vars,
        stub_header,
        big_n_df
    )
}


#' Process the remainder of table or list of tables
#'
#' @param tfrmt tfrmt object
#' @param .data processed wide tbl or list of processed wide tbls
#' @param col_plan_vars col plan converted to vars() to be applied
#' @param stub_header stub header (NULL if none)
#' @param big_n_df tbl of big Ns to apply (if 1 set of overall Ns) or list of tbl of bigNs (if grouping by page)
#' to apply
#'
#' @noRd
apply_tfrmt_subtable_mapper <- function(
    tfrmt,
    .data,
    col_plan_vars,
    stub_header,
    big_n_df
) {
    # there is a list of >1 tables
    if (inherits(.data, "list")) {
        # there is a list of >1 big N tibbles
        if (inherits(big_n_df, "list") && length(big_n_df) > 1) {
            purrr::map2(
                .data,
                big_n_df,
                ~ apply_tfrmt_subtable(
                    tfrmt,
                    .x,
                    col_plan_vars,
                    stub_header,
                    .y
                )
            )
        } else {
            # there is only 1 set of (overall) big Ns
            purrr::map(
                .data,
                ~ apply_tfrmt_subtable(
                    tfrmt,
                    .x,
                    col_plan_vars,
                    stub_header,
                    big_n_df
                )
            )
        }
    } else {
        # there is a single table
        apply_tfrmt_subtable(tfrmt, .data, col_plan_vars, stub_header, big_n_df)
    }
}

#' Processing to apply to each table
#'
#' @param tfrmt tfrmt object
#' @param .data processed wide tbl
#' @param col_plan_vars col plan converted to vars() to be applied
#' @param stub_header stub header (NULL if none)
#' @param big_n_df big Ns to apply
#' @noRd
apply_tfrmt_subtable <- function(
    tfrmt,
    .data,
    col_plan_vars,
    stub_header,
    big_n_df
) {
    if (inherits(big_n_df, "list")) {
        big_n_df <- big_n_df[[1]]
    }

    col_plan_vars <- big_n_df %>%
        tentative_process(
            apply_big_n_df,
            col_plan_vars,
            columns = tfrmt$column,
            value = tfrmt$value,
            fail_desc = "Unable to add big N's"
        )

    tbl_dat_wide_processed <- .data %>%
        #Select before grouping to not have to deal with if it indents or not
        tentative_process(
            apply_col_plan,
            append(
                col_plan_vars,
                rlang::quos(
                    tidyselect::any_of(
                        "..tfrmt_post_space_row"
                    )
                )
            ),
            c(tfrmt$group, tfrmt$label),
            fail_desc = "Unable to subset dataset columns"
        ) %>%
        tentative_process(
            apply_row_grp_lbl,
            tfrmt$row_grp_plan$label_loc,
            tfrmt$group,
            tfrmt$label
        ) %>%
        #Not in a tentative process cause some of the inputs might be null but still valid
        apply_footnote_meta(
            footnote_plan = tfrmt$footnote_plan,
            col_plan_vars = col_plan_vars,
            element_row_grp_loc = tfrmt$row_grp_plan$label_loc,
            tfrmt$group,
            tfrmt$label,
            columns = tfrmt$column
        ) %>%
        tentative_process(
            apply_col_style_plan,
            tfrmt,
            col_plan_vars = col_plan_vars
        ) %>%
        tentative_process(
            remove_grp_cols,
            tfrmt$row_grp_plan$label_loc,
            tfrmt$group,
            tfrmt$label
        ) %>%
        tentative_process(
            apply_post_space_trim,
            fail_desc = "Unable to trim trailing spacer rows"
        )

    structure(
        tbl_dat_wide_processed,
        .col_plan_vars = col_plan_vars,
        .page_note = attr(.data, ".page_note"),
        .stub_header = stub_header,
        class = class(tbl_dat_wide_processed)
    )
}


#' Tentatively apply an element
#'
#' Will only apply the element to the data if the param isn't null
#'
#' @param .data data to process
#' @param fx processing function
#' @param ... inputs supplied to function arguments
#'
#' @return processed data
#' @noRd
tentative_process <- function(.data, fx, ..., fail_desc = NULL) {
    args <- list(...)

    if (any(purrr::map_lgl(args, rlang::is_empty))) {
        out <- .data
    } else {
        out <- .data %>%
            purrr::safely(fx)(...)
        if (!is.null(out[["error"]])) {
            if (is.null(fail_desc)) {
                fx_char <- as.character(substitute(fx))
                fail_desc <- paste0("Unable to to apply ", fx_char, ".")
            }
            error_message <- out[["error"]]$message

            if (error_message == "") {
                error_message <- format(out[["error"]], backtrace = FALSE)
            }

            fail_desc <- paste0(
                fail_desc,
                "\n",
                "Reason: ",
                error_message
            )
            message(fail_desc)

            out <- .data
        } else {
            out <- out$result
        }
    }
    out
}


#' Checks required columns exsist
#'
#' @param .data Data to apply the tfrmt to
#' @param tfrmt tfrmt object to apply to the data
#' @param mock Logical value is this is for a mock or not. By default `FALSE`
#'
#' @return formatted tibble
#' @noRd
validate_cols_match <- function(.data, tfrmt, mock) {
    #Required variables
    if (mock) {
        req_quo <- c("label", "param")
    } else {
        req_quo <- c("label", "param", "value")
    }
    req_var <- c("group", "column")

    .data <- dplyr::ungroup(.data)

    req_quo %>%
        purrr::map(function(x) {
            var_test <- tfrmt[[x]]
            check <- purrr::safely(dplyr::select)(.data, !!var_test)
            if (!is.null(check$error)) {
                stop(
                    paste0(
                        "Variable Specified in '",
                        x,
                        "' doesn't exist in the supplied dataset. Please check the tfrmt and try again."
                    ),
                    call. = FALSE
                )
            }
        })

    req_var %>%
        purrr::map(function(x) {
            var_test <- tfrmt[[x]]
            check <- purrr::safely(dplyr::select)(.data, !!!var_test)
            if (!is.null(check$error)) {
                stop(
                    paste0(
                        "Variable Specified in '",
                        x,
                        "' doesn't exist in the supplied dataset. Please check the tfrmt and try again."
                    ),
                    call. = FALSE
                )
            }
        })
}

#' Arrange data based on quosures
#'
#' @param dat data to arrange
#' @param param list of quosures to arrange on
#'
#' @noRd
arrange_enquo <- function(dat, param) {
    dplyr::arrange(dat, !!!param)
}

#' Clean Spanning column names
#'
#' This function removes the prefix on columns that aren't nested
#' @param data data to rename
#'
#' @return dataset with renaming in needed
#' @noRd
clean_spanning_col_names <- function(data) {
    # Get number of layers
    lyrs <- count_spanning_layers(names(data))
    # remove the layering for unnested columns
    if (lyrs > 0) {
        data <- data %>%
            dplyr::rename_with(~ remove_empty_layers(.x, nlayers = lyrs))
    }
    data
}

count_spanning_layers <- function(x) {
    x %>%
        stringr::str_count(.tlang_delim) %>%
        max()
}


## also used in select_col_plan to process column names the same way
remove_empty_layers <- function(x, nlayers = 1) {
    empty_str <- paste0("^", strrep(paste0("NA", .tlang_delim), nlayers))
    stringr::str_remove(x, empty_str)
}

#' Pivot formatted values into a wide dataset
#'
#' @param data A data.frame for pivoting.
#'
#' @return data pivoted wider
#' @noRd
pivot_wider_tfrmt <- function(data, tfrmt, mock) {
    # check if data can be transformed wide w/o list columns
    num_rec_by_row <- data %>%
        dplyr::group_by(
            dplyr::across(
                c(-!!tfrmt$value, -!!tfrmt$param)
            )
        ) %>%
        dplyr::summarise(
            param_list = list(!!tfrmt$param),
            n = dplyr::n()
        )

    if (any(num_rec_by_row$n > 1)) {
        val_fill <- list("")
        if (!mock) {
            suggested_frmt_structs <- num_rec_by_row %>%
                dplyr::ungroup() %>%
                dplyr::filter(.data$n > 1) %>%
                dplyr::select(-c(!!!tfrmt$column)) %>%
                unique() %>%
                dplyr::group_by(
                    !!!tfrmt$group,
                    .data$param_list
                ) %>%
                dplyr::mutate(
                    label_quote = paste0('"', !!tfrmt$label, '"')
                ) %>%
                dplyr::reframe(
                    label_collapse = as.character(
                        paste(
                            .data$label_quote,
                            collapse = ","
                        )
                    ),
                    !!!tfrmt$group,
                    .data$n
                ) %>%
                unique() %>%
                dplyr::rowwise() %>%
                dplyr::mutate(
                    suggested_frmt_struct = frmt_struct_string(
                        grp = list(!!!tfrmt$group),
                        lbl = .data$label_collapse,
                        param_vals = .data$param_list
                    )
                ) %>%
                dplyr::pull(.data$suggested_frmt_struct) %>%
                paste0("- `", ., "`", collapse = "\n")

            rlang::inform(
                paste0(
                    "Multiple param listed for the same group/label values.\n",
                    "The following frmt_structures may be missing from the body_plan\n",
                    "or the order may need to be changed to:"
                ),
                body = suggested_frmt_structs,
                class = "_tlang_missing_frmt_structs"
            )
        }
    } else {
        val_fill <- ""
    }

    column_cols <- purrr::map_chr(tfrmt$column, rlang::as_name)

    tbl_dat_wide <- data %>%
        dplyr::select(-!!tfrmt$param) %>%
        dplyr::mutate(
            dplyr::across(
                tidyselect::all_of(column_cols),
                ~ as.character(.x)
            ),
            dplyr::across(
                tidyselect::all_of(column_cols),
                ~ dplyr::na_if(.x, "")
            )
        ) %>%
        purrr::quietly(tidyr::pivot_wider)(
            names_from = c(
                starts_with(
                    .tlang_struct_col_prefix
                ),
                !!!tfrmt$column
            ),
            names_sep = .tlang_delim,
            values_from = !!tfrmt$value,
            values_fill = val_fill
        )

    if (
        mock &&
            length(tbl_dat_wide$warnings) > 0 &&
            any(
                stringr::str_detect(
                    tbl_dat_wide$warnings,
                    paste0(
                        "Values from `",
                        rlang::as_label(tfrmt$value),
                        "` are not uniquely identified"
                    )
                )
            )
    ) {
        message(
            "Mock data contains more than 1 param per unique label value. Param values will appear in separate rows."
        )
        tbl_dat_wide <- tbl_dat_wide$result %>%
            tidyr::unnest(cols = tidyselect::everything()) %>%
            clean_spanning_col_names()
    } else {
        tbl_dat_wide <- tbl_dat_wide$result %>%
            clean_spanning_col_names()
    }

    tbl_dat_wide
}


frmt_struct_string <- function(grp, lbl, param_vals) {
    length_lbl <- stringr::str_count(lbl, stringr::fixed(",")) + 1

    group_names <- substitute(grp) %>%
        as.list() %>%
        purrr::map_chr(rlang::as_label) %>%
        .[-1]
    if (length(group_names) > 1) {
        group_val_char <- utils::capture.output(
            dput(
                stats::setNames(
                    grp,
                    group_names
                )
            )
        )
    } else if (length(group_names) == 1) {
        group_val_char <- paste(
            utils::capture.output(dput(grp[[1]])),
            collapse = ""
        )
    } else {
        group_val_char <- "\".default\""
    }

    if (length_lbl > 1) {
        lbl_names <- paste0("c(", lbl, ")")
    } else {
        lbl_names <- lbl
    }

    param_expr_char <- paste0(
        "\"",
        paste0("{", param_vals, "}", collapse = ", "),
        "\""
    )
    param_frmt_char <- paste0(param_vals, " = frmt(\"xx\")", collapse = ", ")

    paste0(
        "frmt_structure(",
        "group_val = ",
        group_val_char,
        ", label_val = ",
        lbl_names,
        ", frmt_combine(",
        param_expr_char,
        ",",
        param_frmt_char,
        "))"
    )
}


#' Check Order Vars
#'
#' @param .data data into apply_tfrmt
#' @param tfrmt tfrmt object to apply to the data
#'
#' @return warning if order variables are causing formatting issues
#'
#' @noRd
check_order_vars <- function(.data, tfrmt) {
    if (!rlang::is_empty(tfrmt$sorting_cols)) {
        # check for values printing on different lines due to incorrect order variables
        if (rlang::is_empty(tfrmt$group)) {
            order_check <- .data %>%
                dplyr::group_by(!!tfrmt$label) %>%
                dplyr::mutate(
                    n1 = dplyr::n_distinct(
                        !!tfrmt$label,
                        !!!tfrmt$sorting_cols
                    ),
                    n2 = dplyr::n_distinct(
                        !!tfrmt$label
                    )
                )
        } else {
            order_check <- .data %>%
                dplyr::group_by(
                    !!!tfrmt$group,
                    !!(tfrmt$label)
                ) %>%
                dplyr::mutate(
                    n1 = dplyr::n_distinct(
                        !!(tfrmt$label),
                        !!!tfrmt$sorting_cols
                    ),
                    n2 = dplyr::n_distinct(
                        !!(tfrmt$label)
                    )
                )
        }

        # print warning if the number of lines printed over is greater than 1
        if (
            sum(order_check$n1) > nrow(order_check) &&
                !all(order_check$n1 == order_check$n2)
        ) {
            message(
                "Note: Some row labels have values printed over more than 1 line.\n This could be due to incorrect sorting variables. Each row in your output table should have only one sorting var combination assigned to it."
            )
        }
    }
}

#' check that the # of big N's correspond to the # of pages
#'
#' @noRd
check_big_n_page <- function(big_n_df, data_wide, tfrmt) {
    if (!is.null(big_n_df) && tfrmt$big_n$by_page) {
        expected_pops <- length(data_wide)
        expected_grp_vars <- attr(data_wide, ".page_grp_vars")
        expected_grp_levs <- purrr::map_dfr(
            data_wide,
            ~ dplyr::select(
                .x,
                tidyselect::all_of(
                    expected_grp_vars
                )
            ) %>%
                dplyr::distinct()
        )
        actual_pops <- length(big_n_df)
        actual_grp_levs <- purrr::map_dfr(
            big_n_df,
            ~ dplyr::select(
                .x,
                tidyselect::any_of(
                    expected_grp_vars
                )
            ) %>%
                dplyr::distinct()
        )

        if (
            !identical(expected_pops, actual_pops) ||
                (!rlang::is_empty(actual_grp_levs) &&
                    !isTRUE(all.equal(
                        expected_grp_levs,
                        actual_grp_levs,
                        check.attributes = FALSE
                    )))
        ) {
            message(
                "Mismatch between big Ns and page_plan. For varying big N's by page (`by_page` = TRUE in `big_n_structure`), data must contain 1 big N value per unique grouping variable/value set to \".default\" in `page_plan` and bigNs must be in order of the data"
            )
        }
    }
}
