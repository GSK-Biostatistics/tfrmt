apply_col_plan <- function(data, col_selection, grp_lbl) {
    if (is.character(col_selection)) {
        quo_col_selections <- purrr::map(col_selection, ~ char_as_quo(.x))
        col_selection <- do.call(vars, quo_col_selections)
    }

    #exclude group and label variables from renaming
    col_selection_grp_lbl <- col_selection %in% grp_lbl
    if (any(col_selection_grp_lbl)) {
        names(col_selection)[col_selection_grp_lbl] <- ""
    }

    dplyr::select(data, !!!col_selection)
}


#' create the stub header for table
#'
#' @noRd
create_stub_head <- function(
    col_plan_vars,
    group,
    label,
    row_grp_plan_label_loc,
    column_grps = NULL
) {
    # all group/label vars
    grps <- purrr::map_chr(c(group, label), rlang::as_label)
    # all column labels
    col_plan_vars_chr <- purrr::map_chr(col_plan_vars, rlang::as_label)

    stub <- ""
    # subset the column labels to just group/label vars
    if (length(grps) > 0 && length(col_plan_vars_chr) > 0) {
        # grab just the groups from col_plan_vars_chr
        col_plan_grps <- col_plan_vars_chr[which(col_plan_vars_chr %in% grps)]
        stub_vars <- col_plan_grps[match(grps, col_plan_grps, nomatch = 0)]
        nms_grps <- names(stub_vars)

        if (length(nms_grps) > 0) {
            stub <- nms_grps

            is_column_grp <- stub_vars %in% column_grps
            group_chr <- purrr::map_chr(group, rlang::as_label)
            if (
                row_grp_plan_label_loc == "column" &&
                    !is.null(column_grps) &&
                    !all(group_chr %in% column_grps)
            ) {
                # one label per column group, then one for the indented label column
                indented_no_empty <- setdiff(nms_grps[!is_column_grp], "")
                stub <- c(nms_grps[is_column_grp], c(indented_no_empty, "")[1])
            } else if (row_grp_plan_label_loc != "column") {
                # only row_grp_plan "column" option gets >1 stub label
                stub_no_empty <- setdiff(stub, "")
                stub <- c(stub_no_empty, "")[1]
            }
        }
    }
    stub
}

#' Creates a named vector explicitly calling all the columns
#'
#' @noRd
create_col_order <- function(data_names, columns, cp) {
    if (is.null(cp)) {
        col_selections <- data_names
    } else {
        if (rlang::is_empty(columns)) {
            # create placeholder
            column_names <- "col"
        } else {
            column_names <- purrr::map_chr(columns, rlang::as_label)
        }

        col_selections <- c()

        for (cp_el_idx in seq_along(cp$dots)) {
            cp_el <- cp$dots[cp_el_idx]
            if (is_span_structure(cp_el[[1]])) {
                col_selections <- col_plan_span_structure_to_vars(
                    x = cp_el,
                    column_names = column_names,
                    data_names = data_names,
                    preselected_cols = col_selections
                )
            } else {
                col_selections <- col_plan_quo_to_vars(
                    x = cp_el,
                    column_names = column_names,
                    data_names = data_names,
                    preselected_cols = col_selections
                )
            }

            col_selections <- col_selections[
                !duplicated(gsub("^-", "", col_selections), fromLast = TRUE)
            ]
        }

        ## add back in the non-specified columns
        if (!cp$.drop) {
            missing_cols <- setdiff(data_names, gsub("^-", "", col_selections))
            col_selections <- c(col_selections, missing_cols)
        }
    }

    quo_col_selections <- purrr::map(col_selections, ~ char_as_quo(.x))

    do.call(vars, quo_col_selections)
}

col_plan_quo_to_vars <- function(
    x,
    column_names,
    data_names,
    preselected_cols,
    return_only_selected = FALSE,
    default_everything_behavior = FALSE
) {
    ## ensure data_names order matches preselected_cols
    split_data_names <- split_data_names_to_df(
        data_names,
        preselected_cols,
        column_names
    )

    col_id <- column_names[length(column_names)]
    col_quo <- rlang::quo(!!rlang::sym(col_id))
    col_name_quo <- rlang::quo(
        !!rlang::sym(paste0("__tfrmt_new_name__", col_id))
    )

    ## only apply tidyselect to _bottom_ column
    data_names_tmp <- split_data_names[[col_id]]

    selected <- eval_col_plan_quo(
        x[[1]],
        data_names_tmp,
        preselected_cols,
        default_everything_behavior = default_everything_behavior
    )

    ## if is subtraction, inverse selection to get subtracted columns and prepend with -
    if (startsWith(rlang::as_label(x[[1]]), "-")) {
        split_data_names <- split_data_names %>%
            dplyr::filter(!(!!col_quo %in% selected)) %>%
            dplyr::mutate(
                subtraction_status = TRUE
            )
    } else {
        split_data_names <- split_data_names %>%
            dplyr::filter(!!col_quo %in% selected)

        if (!is.null(names(x)) && names(x) != "") {
            rename_val <- names(x)

            if (
                is_valid_tidyselect_call(
                    rlang::quo_get_expr(x[[1]])
                ) &&
                    length(selected) > 1
            ) {
                rename_val <- paste0(rename_val, seq_along(selected))
            }

            rows_to_rename <- split_data_names[[rlang::as_label(col_quo)]] %in%
                selected
            split_data_names[
                rows_to_rename,
                rlang::as_label(col_name_quo)
            ] <- rename_val
        }
    }

    unite_df_to_data_names(
        split_data_names,
        preselected_cols,
        column_names,
        return_only_selected = return_only_selected
    )
}

col_plan_span_structure_to_vars <- function(
    x,
    column_names,
    data_names,
    preselected_cols,
    return_only_selected = FALSE
) {
    split_data_names <- split_data_names_to_df(
        data_names,
        preselected_cols,
        column_names
    )

    col_selections <- list()

    ## evaluate selections to identify columns
    for (col_id_idx in seq_along(column_names)) {
        col_id <- column_names[col_id_idx]
        col_quo <- rlang::quo(!!rlang::sym(col_id))
        col_name_quo <- rlang::quo(
            !!rlang::sym(paste0("__tfrmt_new_name__", col_id))
        )

        if (col_id %in% names(x[[1]])) {
            selections <- x[[1]][[col_id]]
            split_data_selections <- list()

            for (sel_id_idx in seq_along(selections)) {
                sel_id <- selections[[sel_id_idx]]
                sel_id_col_selections <- unique(eval_tidyselect_on_colvec(
                    sel_id,
                    split_data_names[[col_id]]
                ))

                is_subtraction_selection <- startsWith(
                    rlang::as_label(sel_id),
                    "-"
                )

                if (is_subtraction_selection) {
                    split_data_selections[[sel_id_idx]] <- split_data_names %>%
                        dplyr::mutate(
                            subtraction_status = dplyr::case_when(
                                !(!!col_quo %in% sel_id_col_selections) ~ TRUE,
                                TRUE ~ FALSE
                            )
                        )
                } else {
                    if (
                        !is.null(names(selections)) &&
                            names(selections)[[sel_id_idx]] != ""
                    ) {
                        rename_val <- names(selections)[[sel_id_idx]]

                        if (
                            is_valid_tidyselect_call(
                                rlang::quo_get_expr(
                                    sel_id
                                )
                            ) &&
                                length(sel_id_col_selections) > 1
                        ) {
                            rename_val <- paste0(
                                rename_val,
                                seq_along(sel_id_col_selections)
                            )
                        }

                        rows_to_rename <- split_data_names[[rlang::as_label(
                            col_quo
                        )]] %in%
                            sel_id_col_selections
                        split_data_names[
                            rows_to_rename,
                            rlang::as_label(col_name_quo)
                        ] <- rename_val
                    }

                    split_data_selections[[sel_id_idx]] <- split_data_names %>%
                        dplyr::filter(!!col_quo %in% sel_id_col_selections)
                }
            }

            split_data_names <- dplyr::bind_rows(split_data_selections) %>%
                unique()

            col_selections[[col_id]] <- split_data_names %>%
                dplyr::pull(!!col_quo) %>%
                unique()
        } else {
            split_data_names <- split_data_names %>%
                dplyr::filter(!is.na(!!col_quo))

            col_selections[[col_id]] <- split_data_names %>%
                dplyr::pull(!!col_quo) %>%
                unique()
        }
    }

    ## create order df
    ords <- do.call(tidyr::crossing, col_selections) %>%
        dplyr::mutate(
            dplyr::across(
                tidyselect::everything(),
                ~ factor(
                    .x,
                    levels = col_selections[[dplyr::cur_column()]]
                )
            )
        ) %>%
        dplyr::arrange(
            dplyr::across(
                tidyselect::everything()
            )
        ) %>%
        dplyr::mutate(
            ord_col = seq_len(
                dplyr::n()
            )
        )

    split_data_names %>%
        dplyr::left_join(
            ords,
            by = names(col_selections)
        ) %>%
        dplyr::arrange(.data$ord_col) %>%
        dplyr::select(-"ord_col") %>%
        unite_df_to_data_names(
            preselected_cols,
            column_names,
            return_only_selected = return_only_selected
        )
}

## given a string - x - see how to convert to a quosure.
##  if negative is TRUE, it will mark it as a `-`.
char_as_quo <- function(x) {
    is_negative <- startsWith(x, "-")
    x <- gsub("^-", "", x) # Removes the leading '-'
    x <- gsub("^`|`$", "", x) # Removes leading/trailing backticks for col names with spaces in

    ## if x is a valid tidyselect call, leave it as is,
    ## otherwise wrap it in "`". This is so we can pass
    ## colnames with spaces (which are common in spanned columns)
    ## to quo. IE `spanned col header__tfrmt_delim__col1`
    x_text <- tryCatch(
        {
            x_lang <- parse(text = x)[[1]]
            if (is_valid_tidyselect_call(x_lang)) {
                x
            } else {
                paste0("`", x, "`")
            }
        },
        error = function(e) {
            paste0("`", x, "`")
        }
    )

    if (is_negative) {
        expr_to_eval <- paste0("rlang::quo(-", x_text, ")")
    } else {
        expr_to_eval <- paste0("rlang::quo(", x_text, ")")
    }

    eval(parse(text = expr_to_eval)[[1]])
}


#' Evaluate a `col_plan` quosure
#'
#' @param x a (single) quosure to evaluate
#'
#' @noRd
eval_col_plan_quo <- function(
    x,
    data_names,
    preselected_vals,
    default_everything_behavior = FALSE
) {
    if (
        identical(rlang::as_label(x), "everything()") &&
            !default_everything_behavior
    ) {
        # dump any pre-selected columns from everything() call. we are _not_ using
        # the default behavior of everything().

        if (!rlang::is_empty(preselected_vals)) {
            data_names <- data_names[-seq_along(preselected_vals)]
        }
    }

    eval_tidyselect_on_colvec(x, data_names)
}


#' Creates a split out data.frame of the potential columns and their spans.
#'
#' Combines the original column names with the potential renamed ones from
#' preselected_cols into a single vector, removing duplicates then splits out
#' the contents into a data.frame.
#'
#' @param data_names original names of the dataset
#' @param preselected_cols named character vector of selected columns from the
#'   dataset. names of the vector reflect the new name to apply
#' @param column_names the original ARD column names as a character vector
#'
#' @noRd
#'
split_data_names_to_df <- function(data_names, preselected_cols, column_names) {
    data_names <- c(preselected_cols, setdiff(data_names, preselected_cols))

    if (is.null(names(data_names))) {
        names(data_names) <- data_names
    } else {
        if (any(is_preserved_name <- !nzchar(names(data_names)))) {
            names(data_names)[is_preserved_name] <- data_names[
                is_preserved_name
            ]
        }
    }

    tibble::tibble(
        original = unname(data_names),
        new_name = names(data_names)
    ) %>%
        dplyr::mutate(
            subtraction_status = startsWith(.data$original, "-"),
            original = stringr::str_remove(.data$original, "^-")
        ) %>%
        tidyr::separate(
            .data$original,
            into = column_names,
            sep = .tlang_delim,
            fill = "left"
        ) %>%
        tidyr::separate(
            .data$new_name,
            into = paste0("__tfrmt_new_name__", column_names),
            sep = .tlang_delim,
            fill = "left"
        )
}

#' Combines the split out data.frame of the potential columns and their spans into a named vector.
#'
#'
#' @param split_data_names tibble containing two columns for every
#'   "column_name" value - one that is the column name, the second is the column
#'   name prepended with "__tfrmt_new_name__". Finally, there is a "subtraction_status" column,
#'   indicating if the column should be subtracted or not.
#' @param preselected_cols named character vector of selected columns from the
#'   dataset. names of the vector reflect the new name to apply
#' @param column_names the original ARD column names as a character vector
#'
#' @noRd
#'
unite_df_to_data_names <- function(
    split_data_names,
    preselected_cols,
    column_names,
    return_only_selected = FALSE
) {
    new_preselected_cols_full <- split_data_names %>%
        tidyr::unite(
            "original",
            -c(
                tidyselect::starts_with(
                    "__tfrmt_new_name__"
                ),
                "subtraction_status"
            ),
            sep = .tlang_delim
        ) %>%
        tidyr::unite(
            "new_name",
            tidyselect::starts_with("__tfrmt_new_name__"),
            sep = .tlang_delim
        ) %>%
        dplyr::mutate(
            dplyr::across(
                c("original", "new_name"),
                ~ remove_empty_layers(
                    .x,
                    length(column_names) - 1
                )
            )
        )

    selected <- new_preselected_cols_full %>%
        dplyr::mutate(
            original = dplyr::case_when(
                .data$subtraction_status ~ paste0("-", .data$original),
                TRUE ~ .data$original
            )
        ) %>%
        dplyr::pull(.data$original)

    new_names <- ifelse(
        new_preselected_cols_full$original !=
            new_preselected_cols_full$new_name,
        new_preselected_cols_full$new_name,
        ""
    )

    names(selected) <- new_names

    if (return_only_selected) {
        selected
    } else {
        c(preselected_cols, selected)
    }
}
