#' Print mock table to GT
#'
#' @param tfrmt tfrmt the mock table will be based off of
#' @param .data Optional data. If this is missing, group values, labels values
#'   and parameter values will be estimated based on the tfrmt
#' @param .default sequence to replace the default values if a dataset isn't
#'   provided
#' @param n_cols the number of columns. This will only be used if mock data isn't
#'   provided. If not supplied, it will default to using the `col_plan` from the
#'   `tfrmt`. If neither are available it will use 3.
#' @param .unicode_ws Whether to convert white space to unicode in preparation for output
#'
#' @return a stylized gt object
#' @export
#'
#' @section Examples:
#'```r
#'
#' # Create tfrmt specification
#' tfrmt_spec <- tfrmt(
#'     label = label,
#'     column = column,
#'     param = param,
#'     body_plan = body_plan(
#'         frmt_structure(
#'             frmt_combine(
#'                 "{count} {percent}",
#'                 count = frmt("xxx"),
#'                 percent = frmt_when(
#'                     "==100" ~ frmt(""),
#'                     "==0" ~ "",
#'                     "TRUE" ~ frmt("(xx.x%)")
#'                 )
#'             )
#'         )
#'     )
#' )
#'
#' # Print mock table using default
#' print_mock_gt(tfrmt = tfrmt_spec)
#'
#'```
#'
#'   \if{html}{\out{ `r "<img src=\"https://raw.githubusercontent.com/GSK-Biostatistics/tfrmt/master/images/example_print_mock_gt1.png\" alt = \"Simple 3 by 3 table without values\" style=\"width:50\\%;\">"` }}
#'
#'```r
#' # Create mock data
#' df <- tidyr::crossing(
#'     label = c("label 1", "label 2", "label 3"),
#'     column = c("placebo", "trt1", "trt2"),
#'     param = c("count", "percent")
#' )
#'
#' # Print mock table using mock data
#' print_mock_gt(tfrmt_spec, df)
#'```
#'
#'   \if{html}{\out{ `r "<img src=\"https://raw.githubusercontent.com/GSK-Biostatistics/tfrmt/master/images/example_print_mock_gt2.png\" alt = \"Simple 3 by 3 table without values, but with column names\" style=\"width:50\\%;\">"` }}
print_mock_gt <- function(
    tfrmt,
    .data = NULL,
    .default = 1:3,
    n_cols = NULL,
    .unicode_ws = TRUE
) {
    # fill param, column if not provided
    if (rlang::quo_is_missing(tfrmt$param)) {
        message(
            "`tfrmt` will need a `param` value to `print_to_gt` when data is available"
        )
        tfrmt$param <- rlang::quo(!!rlang::sym("__tfrmt__param"))
    }
    if (rlang::is_empty(tfrmt$column)) {
        message(
            "`tfrmt` will need `column` value(s) to `print_to_gt` when data is available"
        )
        tfrmt$column <- vars(!!rlang::sym("__tfrmt__column"))
    }

    if (rlang::quo_is_missing(tfrmt$value)) {
        message(
            "Message: `tfrmt` will need `value` value to `print_to_gt` when data is available"
        )
        tfrmt$value <- rlang::quo(!!rlang::sym("__tfrmt__val"))
    }

    if (is.null(tfrmt$body_plan)) {
        tfrmt$body_plan <- body_plan(
            frmt_structure(
                frmt("X.X")
            )
        )
    }

    if (is.null(.data)) {
        .data <- make_mock_data(tfrmt, .default, n_cols)
    } else {
        ## check that if value column exists in data, remove it for mocking
        select_try <- purrr::safely(purrr::quietly(tidyselect::eval_select))(
            tfrmt$value,
            data = .data
        )
        if (!is.null(select_try$result)) {
            message(
                " Removing `",
                rlang::as_label(tfrmt$value),
                "` from input data for mocking."
            )
            .data <- .data[, -select_try$result$result]
        }
    }

    .data |>
        apply_tfrmt(tfrmt, mock = TRUE) |>
        cleaned_data_to_gt(tfrmt, .unicode_ws)
}

#' Print to gt
#'
#' @param tfrmt tfrmt object that will dictate the structure of the table
#' @param .data Data to style in order to make the table
#' @param .unicode_ws Whether to convert white space to unicode in preparation
#' for output
#'
#' @return a stylized gt object
#' @export
#'
#' @section Examples:
#'
#' ```r
#' library(dplyr)
#'
#' # Create tfrmt specification
#' tfrmt_spec <- tfrmt(
#'     label = label,
#'     column = column,
#'     param = param,
#'     value = value,
#'     body_plan = body_plan(
#'         frmt_structure(
#'             frmt_combine(
#'                 "{count} {percent}",
#'                 count = frmt("xxx"),
#'                 percent = frmt_when(
#'                     "==100" ~ frmt(""),
#'                     "==0" ~ "",
#'                     "TRUE" ~ frmt("(xx.x%)")
#'                 )
#'             )
#'         )
#'     )
#' )
#'
#' # Create data
#' df <- tidyr::crossing(
#'     label = c("label 1", "label 2"),
#'     column = c("placebo", "trt1"),
#'     param = c("count", "percent")
#' ) |>
#'     dplyr::mutate(
#'         value = c(24,19,2400/48,1900/38,5,1,500/48,100/38)
#'     )
#'
#' print_to_gt(tfrmt_spec,df)
#'
#' ```
#' \if{html}{\out{
#' `r "<img src=\"https://raw.githubusercontent.com/GSK-Biostatistics/tfrmt/master/images/example_print_to_gt.png\" alt = \"2 by 2 table with labels down the side and placebo and trt1 across the top\" style=\"width:50\\%;\">"`
#' }}
print_to_gt <- function(tfrmt, .data, .unicode_ws = TRUE) {
    check_tfrmt(tfrmt)
    if (missing(.data)) {
        cli::cli_abort(
            "Requires data, if not available please use `print_mock_gt()`"
        )
    }
    rlang::check_data_frame(.data)
    rlang::check_bool(.unicode_ws)

    check_input_vars(tfrmt, c("column", "param", "value"))

    .data |>
        apply_tfrmt(tfrmt) |>
        cleaned_data_to_gt(tfrmt, .unicode_ws)
}


#' Do all the formatting for the GT
#' @rdname cleaned_data_to_gt
#' @export
cleaned_data_to_gt <- function(.data, tfrmt, .unicode_ws) {
    UseMethod("cleaned_data_to_gt", .data)
}

#' Apply formatting to a list of tables
#'
#' @param .data list of cleaned datasets
#' @param tfrmt tfrmt
#' @param .unicode_ws Whether to convert white space to unicode in preparation for output
#'
#' @return gt_group object
#' @rdname cleaned_data_to_gt
#' @export
#'
#' @keywords internal
cleaned_data_to_gt.list <- function(.data, tfrmt, .unicode_ws) {
    purrr::map(.data, cleaned_data_to_gt.default, tfrmt, .unicode_ws) %>%
        gt::gt_group(.list = .)
}
#' Apply formatting to a single table
#'
#' @param .data cleaned dataset
#' @param tfrmt tfrmt
#' @param .unicode_ws Whether to convert white space to unicode in preparation for output
#'
#' @return GT object
#' @rdname cleaned_data_to_gt
#' @export
#'
#' @keywords internal
cleaned_data_to_gt.default <- function(.data, tfrmt, .unicode_ws) {
    existing_grp <- tfrmt$group %>%
        purrr::keep(function(x) {
            rlang::as_label(x) %in% names(.data)
        })
    rowname_col <- NULL

    if (length(existing_grp) > 0) {
        if (
            !is.null(tfrmt$row_grp_plan) &&
                tfrmt$row_grp_plan$label_loc$location != "column"
        ) {
            .data <- .data %>%
                dplyr::group_by(!!!existing_grp)
        } else {
            # drop groups into row names
            rowname_col <- existing_grp
        }
    }

    if (!"..tfrmt_row_grp_lbl" %in% names(.data)) {
        # keep attribute for footnotes
        attr_footnote <- attr(.data, ".footnote_locs")
        attr_stub_header <- attr(.data, ".stub_header")
        .data <- dplyr::mutate(
            .data,
            ..tfrmt_row_grp_lbl = FALSE
        )
        attr(.data, ".footnote_locs") <- attr_footnote
        attr(.data, ".stub_header") <- attr_stub_header
    }

    if (
        !rlang::quo_is_missing(tfrmt$label) &&
            rlang::as_label(tfrmt$label) %in% names(.data)
    ) {
        rowname_col <- c(rowname_col, tfrmt$label)
    }

    # convert to character if not null
    rowname_col <- if (!is.null(rowname_col)) {
        purrr::map_chr(rowname_col, rlang::as_label)
    }

    gt_out <- .data %>%
        gt::gt(
            rowname_col = rowname_col
        ) %>%
        gt::sub_missing(
            rows = .data$..tfrmt_row_grp_lbl,
            missing_text = ""
        ) %>%
        gt::cols_hide(
            columns = "..tfrmt_row_grp_lbl"
        ) %>%
        format_gt_column_labels(.data)

    # group label in its own column
    if (
        !is.null(tfrmt$row_grp_plan) &&
            tfrmt$row_grp_plan$label_loc$location == "column"
    ) {
        gt_out <- gt_out %>%
            gt::tab_options(
                row_group.as_column = TRUE
            )
    }

    # stub header
    if (!is.null(attr(.data, ".stub_header"))) {
        gt_out <- gt_out %>%
            gt::tab_stubhead(
                label = do.call(
                    gt::md,
                    list(
                        attr(
                            .data,
                            ".stub_header"
                        )
                    )
                )
            )
    }

    gt_out_final <- gt_out %>%
        gt::tab_style(
            style = list(
                gt::cell_text(
                    whitespace = "pre-wrap",
                    align = "left"
                )
            ),
            locations = list(
                gt::cells_stub(
                    columns = rowname_col
                ),
                gt::cells_row_groups()
            )
        ) %>%
        gt::tab_options(
            table.font.size = 14,
            data_row.padding = gt::px(1),
            summary_row.padding = gt::px(1),
            grand_summary_row.padding = gt::px(1),
            footnotes.padding = gt::px(1),
            source_notes.padding = gt::px(1),
            row_group.padding = gt::px(1),
            stub.border.width = gt::px(0),
            stub.border.color = "transparent",
            stub_row_group.border.width = gt::px(0),
            stub_row_group.border.color = "transparent",
            row_group.border.bottom.width = gt::px(0),
            row_group.border.bottom.color = "transparent",
            row_group.border.top.color = "transparent",
            table.font.names = c("Courier", gt::default_fonts()),
            page.numbering = TRUE,
            page.header.use_tbl_headings = FALSE,
            page.footer.use_tbl_notes = TRUE,
            page.orientation = "landscape"
        ) %>%
        gt::tab_style(
            style = gt::cell_text(
                whitespace = "pre-wrap",
                align = "center"
            ),
            locations = list(
                gt::cells_column_spanners(),
                gt::cells_column_labels(),
                gt::cells_body(
                    columns = tidyselect::everything()
                )
            )
        ) %>%
        gt::tab_style(
            style = gt::cell_borders(
                sides = c("top", "bottom"),
                color = "transparent"
            ),
            locations = list(
                gt::cells_body(
                    columns = tidyselect::everything(),
                    rows = tidyselect::everything()
                ),
                gt::cells_stub(),
                gt::cells_row_groups()
            )
        ) %>%
        gt::tab_style(
            style = gt::cell_borders(
                sides = "top",
                color = "transparent",
                weight = gt::px(0)
            ),
            locations = list(
                gt::cells_column_labels()
            )
        ) %>%
        gt::tab_style(
            style = gt::cell_borders(
                sides = "bottom",
                weight = gt::px(0),
                color = "transparent"
            ),
            locations = list(
                gt::cells_column_spanners()
            )
        ) %>%
        gt::tab_style(
            style = gt::cell_text(
                font = c("Courier", gt::default_fonts())
            ),
            locations = list(
                gt::cells_body(),
                gt::cells_row_groups(),
                gt::cells_stub(),
                gt::cells_column_labels(),
                gt::cells_column_spanners()
            )
        )

    # remove vertical line
    if (utils::packageVersion("gt") >= "1.3.0") {
        gt_out_final <- gt_out_final %>%
            gt::tab_options(
                stub.separate = FALSE
            )
    }

    # add page note if applicable
    if (
        !is.null(attr(.data, ".page_note")) &&
            !is.null(tfrmt$page_plan) &&
            tfrmt$page_plan$note_loc != "noprint"
    ) {
        if (tfrmt$page_plan$note_loc == "preheader") {
            gt_out_final <- gt_out_final %>%
                gt::tab_header(
                    title = md_wrap(tfrmt$title),
                    subtitle = md_wrap(tfrmt$subtitle),
                    preheader = attr(.data, ".page_note")
                )
        } else if (tfrmt$page_plan$note_loc == "subtitle") {
            title <- tfrmt$title %||% ""
            subtitle <- paste0(
                tfrmt$subtitle,
                attr(.data, ".page_note"),
                collapse = "\n"
            )

            gt_out_final <- gt_out_final %>%
                gt::tab_header(
                    title = md_wrap(title),
                    subtitle = md_wrap(subtitle)
                )
        } else {
            gt_out_final <- gt_out_final %>%
                gt::tab_header(
                    title = md_wrap(tfrmt$title),
                    subtitle = md_wrap(tfrmt$subtitle)
                )

            if (tfrmt$page_plan$note_loc == "source_note") {
                gt_out_final <- gt_out_final %>%
                    gt::tab_source_note(
                        md_wrap(attr(.data, ".page_note"))
                    )
            }
        }
    } else {
        gt_out_final <- gt_out_final %>%
            gt::tab_header(
                title = md_wrap(tfrmt$title),
                subtitle = md_wrap(tfrmt$subtitle)
            )
    }

    # convert white space to unicode
    if (.unicode_ws) {
        gt_out_final <- gt_out_final %>%
            convert_ws_unicode()
    }

    # add footnotes and output
    gt_out_final %>%
        apply_footnote_plan(tfrmt, attr(.data, ".footnote_locs"))
}


#' Format gt column labels
#'
#' Makes a gt object and applies the spanning labels if relevant, as well as
#' markdown formatting of all column labels
#'
#' @param gt_table gt object
#' @param .data data used to make `gt_table`, with spanning levels in the
#'   column names separated by `.tlang_delim`
#'
#' @return gt object
#' @noRd
format_gt_column_labels <- function(gt_table, .data) {
    col_names <- names(.data)

    spanners <- spanner_runs(col_names)
    for (i in seq_len(nrow(spanners))) {
        # convert column spanning labels to markdown format
        gt_table <- gt_table %>%
            gt::tab_spanner(
                gt::md(spanners$label[i]),
                columns = tidyselect::all_of(spanners$set[[i]]),
                id = spanners$id[i],
                # runs are already contiguous; never let gt move columns
                gather = FALSE
            )
    }

    # lowest level label: the part after the last delimiter (the whole name if
    # the column has no spanners). Not a "^.*" regex: labels can contain "\n"
    # (e.g. big Ns) and "." does not match it
    col_labels <- purrr::map_chr(
        stringr::str_split(col_names, .tlang_delim),
        dplyr::last
    )
    names(col_labels) <- col_names

    # convert lowest level column labels to markdown format
    gt_table %>%
        gt::cols_label(
            .list = purrr::map(col_labels, gt::md)
        )
}

#' Convert gt whitespace to unicode text
#'
#' @param gt_table gt object
#'
#' @return gt object
#' @noRd
convert_ws_unicode <- function(gt_table) {
    locations <- list(gt::cells_body())

    if (
        sum(
            c(
                !is.na(gt_table[["_stub_df"]]$row_id),
                !is.na(gt_table[["_stub_df"]]$group_id)
            ) >
                0
        )
    ) {
        locations <- c(locations, list(gt::cells_stub()))
    }

    gt_table %>%
        gt::text_transform(
            locations = locations,
            fn = function(x) {
                # leading and trailing whitespace is nonbreaking unicode whitespace to preserve alignment
                x_trimmed <- stringr::str_trim(x)
                space_left <- stringr::str_match(x, "^\\s*") %>% nchar()
                space_right <- stringr::str_match(x, "\\s*$") %>% nchar()
                space_right[!nzchar(x_trimmed)] <- 0

                stringr::str_c(
                    stringr::str_dup("\U00A0", space_left),
                    # 2 or more spaces are split into a combination of unicode whitespaces and
                    # regular spaces for latex collapsing
                    stringr::str_replace_all(
                        x_trimmed,
                        pattern = "\\s{2,}",
                        break_duplicate_whitespace
                    ),
                    stringr::str_dup("\U00A0", space_right)
                )
            }
        )
}

# split duplicate space characters with unicode whitespace ones
#' @param x whitespace vector of strings of length >1
#' @noRd
break_duplicate_whitespace <- function(x) {
    for (i in seq_along(x)) {
        n_spaces <- nchar(x[i])
        if (n_spaces > 1 && !is.na(x[i])) {
            #want to swap every even indice for a unicode character
            even_chars <- seq(from = 2, to = n_spaces, by = 2)
            for (j in even_chars) {
                stringr::str_sub(x[i], j, j) <- "\u00A0"
            }
        }
    }

    x
}

# Wrap a string in gt::md() for markdown rendering, passing through NULL and
# empty strings unchanged to preserve default gt behavior
md_wrap <- function(x) {
    if (is.null(x) || identical(x, "")) {
        return(x)
    }
    gt::md(x)
}

#' Find the spanners to apply to the column labels
#'
#' A spanner covers a run of adjacent columns that share the same label at
#' that level and at every level above it, so the same label can appear as
#' several spanners (e.g. a "95 % CI" spanner under each treatment).
#'
#' @param col_names column names of the data, with spanning levels separated by
#'   `.tlang_delim`
#'
#' @return tibble with one row per spanner, deepest level first: `level`
#'   (1 = top), `label`, `set` (columns covered) and `id` (unique gt id)
#' @noRd
spanner_runs <- function(col_names) {
    is_spanning <- stringr::str_detect(col_names, .tlang_delim)
    if (!any(is_spanning)) {
        return(tibble::tibble(
            level = integer(),
            label = character(),
            set = list(),
            id = character()
        ))
    }
    lbls <- stringr::str_split(col_names, .tlang_delim, simplify = TRUE)
    # columns without spanners have no label at any level, so they split runs
    lbls[!is_spanning, ] <- NA

    # deepest level first: gt puts each new spanner one level above any
    # spanner already covering its columns
    runs <- purrr::map(rev(seq_len(ncol(lbls) - 1)), function(lvl) {
        # one spanner per run of adjacent columns with the same labels at this
        # level and every level above it
        run <- dplyr::consecutive_id(
            as.data.frame(lbls[, seq_len(lvl), drop = FALSE])
        )
        tibble::tibble(
            level = lvl,
            label = lbls[, lvl],
            col = col_names,
            run = run
        ) %>%
            dplyr::filter(!is.na(.data$label), .data$label != "NA") %>%
            dplyr::summarise(
                set = list(.data$col),
                .by = c("level", "run", "label")
            ) %>%
            dplyr::select(-"run")
    }) %>%
        dplyr::bind_rows()

    # gt needs ids that are unique across spanners and columns. The first
    # spanner added with a label (deepest level, then leftmost) keeps the label
    # as its id, so `gt::cells_column_spanners("<label>")` keeps working on
    # print_to_gt() output; the others get `.spanner_id_sep` and a number
    runs$id <- utils::tail(
        make.unique(c(col_names, runs$label), sep = .spanner_id_sep),
        nrow(runs)
    )
    runs
}
