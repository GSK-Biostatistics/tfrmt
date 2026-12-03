#' check in tfrmt that the column and col_plan are compatable
#' @noRd
#' @param x tfrmt to be checked
check_column_and_col_plan <- function(x) {
    multi_column_defined <- length(x$column) > 1
    if (!is.null(x$col_plan)) {
        span_strucs_idx <- sapply(x$col_plan$dots, is_span_structure)
        span_structures_defined <- any(span_strucs_idx)
        span_structs <- x$col_plan$dots[span_strucs_idx]
    } else {
        span_structures_defined <- FALSE
        span_structs <- NULL
    }

    if (!multi_column_defined && span_structures_defined) {
        if (length(x$column) == 1) {
            n_col_desc <- "A single column defined in `column` argument of tfrmt "
        } else {
            n_col_desc <- "No columns defined in the `column` argument of tfrmt "
        }

        rlang::abort(
            paste0(
                n_col_desc,
                "but provided a span_structure() in `col_plan`.\n",
                "span_structure()'s are only valid when multiple `column` values are provided.\n",
                "Add values to `column` or remove span_structures from `col_plan()`"
            ),
            class = "_tfrmt_invalid_col_plan"
        )
    }

    if (span_structures_defined) {
        column_strings <- purrr::map_chr(x$column, rlang::as_label)

        for (struct in span_structs) {
            if (!all(vals <- names(struct) %in% column_strings)) {
                rlang::abort(
                    "Columns defined in `span_structure` are not defined columns in the tfrmt",
                    body = paste0(
                        "Column Values: ",
                        paste0("`", column_strings, "`", collapse = ", "),
                        "\n",
                        "Invalid Column Names in Span Structure: ",
                        paste0("`", names(struct)[!vals], "`", collapse = ", ")
                    ),
                    class = "_tfrmt_invalid_span_structure_col"
                )
            }
        }
    }
}

#' check that in tfrmt that the group var and body_plan is consistent
#' @noRd
#' @param x tfrmt to be checked
#'
check_group_var_consistency <- function(x) {
    if (!rlang::is_empty(x$group)) {
        group_var_consistency_message <- trimws(
            paste(
                c(
                    check_group_var_consistency_body_plan(x),
                    check_group_var_consistency_row_grp_plan(x),
                    check_group_var_consistency_footnote_plan(x)
                ),
                collapse = "\n"
            )
        )

        if (!identical(group_var_consistency_message, "")) {
            rlang::abort(
                group_var_consistency_message,
                class = "_tfrmt_mismatched_group_vals"
            )
        }
    }
}

check_group_var_consistency_body_plan <- function(x) {
    if (!is.null(x$body_plan)) {
        is_invalid_body_plan <- FALSE
        is_invalid_body_plan_message <- "Inconsistencies between group and body_plan"
        group_as_char <- purrr::map_chr(x$group, rlang::as_label)

        for (idx in seq_along(x$body_plan)) {
            struct <- x$body_plan[[idx]]
            ## if the group_vars is a list, check that the names are matching group vars
            if (is.list(struct$group_val)) {
                struct_groups <- names(struct$group_val)
                invalid_group_idx <- !struct_groups %in% group_as_char

                if (any(invalid_group_idx)) {
                    is_invalid_body_plan <- TRUE
                    invalid_groups <- struct_groups[invalid_group_idx]
                    is_invalid_body_plan_message <- c(
                        is_invalid_body_plan_message,
                        paste0(
                            paste0(
                                "Invalid Format Structure in body_plan at position `",
                                idx,
                                "`:\n"
                            ),
                            paste0(
                                "  Malformed Group: ",
                                toString(invalid_groups),
                                "\n"
                            )
                        )
                    )
                }
            }
        }

        if (is_invalid_body_plan) {
            is_invalid_body_plan_message
        }
    }
}

#' Check `column_grps` / `indented_grps` in the row_grp_plan label location
#'
#' Named variables must be group variables, together they must cover all group
#' variables (if both are supplied), and column groups must be the leading
#' levels of `group`.
#'
#' @noRd
#' @param x tfrmt to be checked
#'
check_row_grp_loc_grps <- function(x) {
    label_loc <- x$row_grp_plan$label_loc
    if (
        rlang::is_empty(x$group) ||
            is.null(label_loc) ||
            (is.null(label_loc$column_grps) && is.null(label_loc$indented_grps))
    ) {
        return(invisible(NULL))
    }

    group_as_char <- unname(purrr::map_chr(x$group, rlang::as_label))

    not_grps <- setdiff(
        c(label_loc$column_grps, label_loc$indented_grps),
        group_as_char
    )
    if (length(not_grps) > 0) {
        rlang::abort(
            paste0(
                "`column_grps`/`indented_grps` in `element_row_grp_loc()` must be `group` variables. ",
                "Not found in `group`: ",
                toString(not_grps)
            ),
            class = "_tfrmt_invalid_row_grp_loc_grps"
        )
    }

    if (!is.null(label_loc$column_grps) && !is.null(label_loc$indented_grps)) {
        missing_grps <- setdiff(
            group_as_char,
            c(label_loc$column_grps, label_loc$indented_grps)
        )
        if (length(missing_grps) > 0) {
            rlang::abort(
                paste0(
                    "When both `column_grps` and `indented_grps` are supplied they must ",
                    "include every `group` variable. Missing: ",
                    toString(missing_grps)
                ),
                class = "_tfrmt_invalid_row_grp_loc_grps"
            )
        }
    }

    column_grps <- row_grp_loc_column_grps(label_loc, x$group)
    if (!identical(column_grps, group_as_char[seq_along(column_grps)])) {
        rlang::abort(
            paste0(
                "`column_grps` must be the leading levels of `group` (",
                toString(group_as_char),
                "). Column group(s) nested under an indented group: ",
                toString(setdiff(
                    column_grps,
                    group_as_char[seq_along(column_grps)]
                ))
            ),
            class = "_tfrmt_invalid_row_grp_loc_grps"
        )
    }
}

check_group_var_consistency_row_grp_plan <- function(x) {
    if (!is.null(x$row_grp_plan)) {
        is_invalid_row_grp_plan <- FALSE
        is_invalid_row_grp_plan_message <- "Inconsistencies between group and row_grp_plan row_grp_structures"
        group_as_char <- purrr::map_chr(x$group, rlang::as_label)

        for (idx in seq_along(x$row_grp_plan$struct_list)) {
            struct <- x$row_grp_plan$struct_list[[idx]]
            ## if the group_vars is a list, check that the names are matching group vars
            if (is.list(struct$group_val)) {
                struct_groups <- names(struct$group_val)
                invalid_group_idx <- !struct_groups %in% group_as_char

                if (any(invalid_group_idx)) {
                    is_invalid_row_grp_plan <- TRUE
                    invalid_groups <- struct_groups[invalid_group_idx]
                    is_invalid_row_grp_plan_message <- c(
                        is_invalid_row_grp_plan_message,
                        paste0(
                            paste0(
                                "Invalid Format Structure in row_grp_plan for row_grp_structure `",
                                idx,
                                "`:\n"
                            ),
                            paste0(
                                "  Malformed Group: ",
                                toString(invalid_groups),
                                "\n"
                            )
                        )
                    )
                }
            }
        }

        if (is_invalid_row_grp_plan) {
            is_invalid_row_grp_plan_message
        }
    }
}

check_group_var_consistency_footnote_plan <- function(x) {
    if (!is.null(x$footnote_plan)) {
        is_invalid_footnote_plan <- FALSE
        is_invalid_footnote_plan_message <- "Inconsistencies between group and footnote_plan footnote_structures"
        group_as_char <- purrr::map_chr(x$group, rlang::as_label)

        for (idx in seq_along(x$footnote_plan$struct_list)) {
            struct <- x$footnote_plan$struct_list[[idx]]
            ## if the group_vars is a list, check that the names are matching group vars
            if (is.list(struct$group_val)) {
                struct_groups <- names(struct$group_val)
                invalid_group_idx <- !struct_groups %in% group_as_char

                if (any(invalid_group_idx)) {
                    is_invalid_footnote_plan <- TRUE
                    invalid_groups <- struct_groups[invalid_group_idx]
                    is_invalid_footnote_plan_message <- c(
                        is_invalid_footnote_plan_message,
                        paste0(
                            paste0(
                                "Invalid Format Structure in footnote_plan for footnote_structure `",
                                idx,
                                "`:\n"
                            ),
                            paste0(
                                "  Malformed Group: ",
                                toString(invalid_groups),
                                "\n"
                            )
                        )
                    )
                }
            }
        }

        if (is_invalid_footnote_plan) {
            is_invalid_footnote_plan_message
        }
    }
}

#' check that in tfrmt that only the top level group gets styling if
#' row_grp_plan has and body_plan is consistent
#' @noRd
#' @param x tfrmt to be checked
#'
check_col_style_row_grp_consistency <- function(x) {
    if (
        !rlang::is_empty(x$group) &&
            !is.null(x$col_style_plan) &&
            !rlang::is_empty(x$row_grp_plan)
    ) {
        is_invalid_plan <- FALSE
        is_invalid_plan_message <- "Invalid Entries based on col_align_plan and row_grp_plan"
        group_as_char <- purrr::map_chr(x$group, rlang::as_label)

        r_grp_plan_col_loc <- x$row_grp_plan$label_loc$location

        # group variables that keep their own column in the output
        if (identical(r_grp_plan_col_loc, "column")) {
            grp_has_col <- group_as_char %in%
                row_grp_loc_column_grps(x$row_grp_plan$label_loc, x$group)
        } else {
            grp_has_col <- seq_along(group_as_char) == 1
        }

        col_align_plan_as_char <- x$col_style_plan %>%
            lapply(function(x) x$cols %>% purrr::map_chr(rlang::as_label))
        for (cap_vars_idx in seq_along(col_align_plan_as_char)) {
            grp_in_cap <- group_as_char %in%
                col_align_plan_as_char[[cap_vars_idx]]

            if (any(grp_in_cap & !grp_has_col)) {
                is_invalid_plan <- TRUE
                invalid_groups <- group_as_char[grp_in_cap]
                is_invalid_plan_message <- c(
                    is_invalid_plan_message,
                    paste0(
                        paste0(
                            "Invalid col_style_structure in row_grp_plan at position `",
                            cap_vars_idx,
                            "`:\n"
                        ),
                        paste0(
                            "  `col` value",
                            ifelse(length(invalid_groups) > 1, "s", ""),
                            ": ",
                            toString(invalid_groups),
                            "\n"
                        )
                    )
                )
            }
        }

        if (is_invalid_plan) {
            rlang::abort(
                is_invalid_plan_message,
                class = "_tfrmt_invalid_row_grp_col_style_plan"
            )
        }
    }
}


check_footnote_plan <- function(x) {
    if (!rlang::is_empty(x$footnote_plan)) {
        for (i in seq_along(x$footnote_plan$struct_list)) {
            # if multiple columns then column_val must be a named list
            if (
                length(x$column) > 1 &&
                    !is.list(x$footnote_plan$struct_list[[i]]$column_val) &&
                    !is.null(x$footnote_plan$struct_list[[i]]$column_val)
            ) {
                stop(
                    "when tfrmt contains multiple columns, column_val must be a named list"
                )
            }

            # if multiple groups then group_val must be a named list
            if (
                length(x$group) > 1 &&
                    !is.list(x$footnote_plan$struct_list[[i]]$group_val) &&
                    !is.null(x$footnote_plan$struct_list[[i]]$group_val)
            ) {
                stop(
                    "when tfrmt contains multiple groups, group_val must be a named list"
                )
            }
        }
    }
}


#' Check if the plan parameter is supplied the correct plan function in tfrmt object
#' @noRd
#' @param tfrmt_object tfrmt object to be checked
#' @param plan name of plan, e.g., "col_style_plan"
#' @param parent_env parent environment
#'
check_plan <- function(tfrmt_object, plan, parent_env = rlang::caller_env()) {
    # extract the plan element from the tfrmt_object
    plan_element <- tfrmt_object[[plan]]

    # check if the user supplied a value to the plan parameter
    if (!is.null(plan_element)) {
        # check if the plan element inherits the plan attribute
        if (!inherits(plan_element, plan)) {
            # display error message
            rlang::abort(
                paste0(
                    "Invalid input supplied to the `",
                    plan,
                    "` parameter. Please supply a `",
                    plan,
                    "()`."
                ),
                call = parent_env
            )
        }
    }
}


check_big_n <- function(tfrmt_object, parent_env = rlang::caller_env()) {
    # extract the big_n element from the tfrmt_object
    big_n_element <- tfrmt_object[["big_n"]]

    # check if the user supplied a value to the big_n parameter
    if (!is.null(big_n_element)) {
        # check if the big_n element inherits the big_n_structure
        if (!inherits(big_n_element, "big_n_structure")) {
            # display error message
            rlang::abort(
                paste0(
                    "Invalid input supplied to the `big_n` parameter. Please supply a `big_n_structure()`."
                ),
                call = parent_env
            )
        }
    }
}


#' Check that required tfrmt input variables are supplied
#'
#' @param tfrmt_object tfrmt object to check
#' @param var_names character vector of variable names to check
#' @param parent_env parent environment for error reporting
#'
#' @noRd
check_input_vars <- function(
    tfrmt_object,
    var_names,
    parent_env = rlang::caller_env()
) {
    missing_vars <- character(0)
    for (var_name in var_names) {
        var_val <- tfrmt_object[[var_name]]
        is_missing <- if (var_name == "column") {
            rlang::is_empty(var_val)
        } else {
            rlang::quo_is_missing(var_val)
        }
        if (is_missing) {
            missing_vars <- c(missing_vars, var_name)
        }
    }
    if (length(missing_vars) > 0) {
        cli::cli_abort(
            c(
                "No value{?s} supplied to {.arg {missing_vars}} in {.fun tfrmt}.",
                "i" = "Please supply {.arg {missing_vars}} column{?s}."
            ),
            call = parent_env
        )
    }
}
