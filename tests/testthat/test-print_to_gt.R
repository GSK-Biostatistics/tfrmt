test_that("convert_ws_unicode works as expected", {
    gt_with_ws <- data.frame(
        group = "    trailing.   and.   leading.  ws.   ",
        value = " ( x  x)",
        stringsAsFactors = FALSE
    ) |>
        gt::gt()

    gt_with_unicode <- convert_ws_unicode(gt_with_ws)

    # test that metadata is present in gt ready to apply transform

    # columns to apply to
    expect_identical(
        gt_with_unicode$`_transforms`[[1]]$resolved$colnames,
        c("group", "value")
    )

    # rows to apply to
    expect_identical(
        gt_with_unicode$`_transforms`[[1]]$resolved$rows,
        1L
    )

    # function to apply
    whitespace_function <- gt_with_unicode$`_transforms`[[1]]$fn

    test_strings <- c(
        "nospaces",
        " single spaces ",
        "  multiple   spaces  ",
        # 1 3 1 4 2 1
        "combination of   single and    multiple  spaces ",
        NA,
        "     leading    whitespace",
        "trailing  whitespace     "
    )

    unicode_strings <- c(
        "nospaces",
        "\u00A0single spaces\u00A0",
        "\u00A0\u00A0multiple \u00A0 spaces\u00A0\u00A0",
        "combination of \u00A0 single and \u00A0 \u00A0multiple \u00A0spaces\u00A0",
        NA,
        "\u00A0\u00A0\u00A0\u00A0\u00A0leading \u00A0 \u00A0whitespace",
        "trailing \u00A0whitespace\u00A0\u00A0\u00A0\u00A0\u00A0"
    )

    expect_identical(
        whitespace_function(test_strings),
        unicode_strings
    )
})

test_that("print_to_gt() works", {
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~group  , ~label  , ~span1   , ~span2  , ~lower     , ~param , ~val ,
        "mygrp" , "mylbl" , "span01" , "span1" , "lower1_a" , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "span01" , "span1" , "lower1_b" , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "span01" , "span2" , "lower2_a" , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "span01" , "span2" , "lower2_b" , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "span02" , "span3" , "lower2_a" , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "span02" , "span3" , "lower2_b" , "prm"  ,    1
    )
    # nolint end

    tfrmt_plan <- tfrmt(
        group = "group",
        label = "label",
        param = "param",
        column = c("span1", "span2", "lower"),
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("x.xx")
            )
        )
    )

    expect_no_error(
        print_to_gt(
            tfrmt_plan,
            .data = test_data
        )
    )

    expect_snapshot(
        print_to_gt(
            tfrmt_plan,
            .data = test_data
        )[["_data"]]
    )
})

test_that("print_to_gt() complains with incorrect inputs", {
    # complains when the `.data` argument is not a data.frame
    tfrmt_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_snapshot(
        error = TRUE,
        print_to_gt(tfrmt_plan, "foo")
    )
})

test_that("print_mock_gt() messages when tfrmt$param is missing", {
    # no message when tfrmt$param is not empty
    tfrmt_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_no_message(
        print_mock_gt(
            tfrmt_plan
        )
    )

    # message when tfrmt$param is empty
    tfrmt_plan_no_param <- tfrmt(
        label = label,
        column = column,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_message(
        print_mock_gt(
            tfrmt_plan_no_param
        ),
        "`tfrmt` will need a `param` value to `print_to_gt` when data is available",
        fixed = TRUE
    )
    expect_snapshot(
        print_mock_gt(
            tfrmt_plan_no_param
        )[["_data"]]
    )
})

test_that("print_to_gt() errors when required variables are missing", {
    tfrmt_no_param <- tfrmt(
        group = rowlbl1,
        label = rowlbl2,
        column = column,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt("")
            )
        )
    )

    expect_error(
        print_to_gt(tfrmt_no_param, data_demog),
        "No value supplied to `param` in `tfrmt()"
    )

    tfrmt_no_column <- tfrmt(
        group = rowlbl1,
        label = rowlbl2,
        value = value,
        param = param,
        body_plan = body_plan(
            frmt_structure(
                frmt("")
            )
        )
    )

    expect_error(
        print_to_gt(tfrmt_no_column, data_demog),
        "No value supplied to `column` in `tfrmt()"
    )

    # multiple missing variables reported together
    tfrmt_missing_many <- tfrmt(
        group = rowlbl1,
        label = rowlbl2,
        body_plan = body_plan(
            frmt_structure(
                frmt("")
            )
        )
    )

    expect_error(
        print_to_gt(tfrmt_missing_many, data_demog),
        "No values supplied to `column`, `param`, and `value` in `tfrmt()`.",
        fixed = TRUE
    )
})

test_that("print_mock_gt() messages when tfrmt$column is missing", {
    # no message when tfrmt$column is not missing
    tfrmt_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_no_message(
        print_mock_gt(
            tfrmt_plan
        )
    )

    # message when tfrmt$column is missing
    tfrmt_plan_no_column <- tfrmt(
        label = label,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_message(
        print_mock_gt(
            tfrmt_plan_no_column
        ),
        "`tfrmt` will need `column` value(s) to `print_to_gt` when data is available",
        fixed = TRUE
    )

    expect_snapshot(
        print_mock_gt(
            tfrmt_plan_no_column
        )[["_data"]]
    )
})

test_that("print_mock_gt() messages when tfrmt$value is missing", {
    # no message when tfrmt$value is not missing
    tfrmt_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_no_message(
        print_mock_gt(
            tfrmt_plan
        )
    )

    # message when tfrmt$value is missing
    tfrmt_plan_no_value <- tfrmt(
        label = label,
        column = column,
        param = param,
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{count} {percent}",
                    count = frmt("xxx"),
                    percent = frmt_when(
                        "==100" ~ frmt(""),
                        "==0" ~ "",
                        "TRUE" ~ frmt("(xx.x%)")
                    )
                )
            )
        )
    )

    expect_message(
        print_mock_gt(
            tfrmt_plan_no_value
        ),
        "`tfrmt` will need `value` value to `print_to_gt` when data is available",
        fixed = TRUE
    )

    expect_snapshot(
        print_mock_gt(
            tfrmt_plan_no_value
        )[["_data"]]
    )
})

test_that("print_mock_gt() with missing body_plan", {
    # when tfrmt$body_plan is missing, one is made up on the fly
    tfrmt_plan_no_body_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value
    )

    expect_no_message(
        print_mock_gt(
            tfrmt_plan_no_body_plan
        )
    )

    tfrmt_plan_default_body_plan <- tfrmt(
        label = label,
        column = column,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                frmt("X.X")
            )
        )
    )

    expect_snapshot(
        print_mock_gt(
            tfrmt_plan_no_body_plan
        )[["_data"]]
    )

    expect_identical(
        print_mock_gt(
            tfrmt_plan_no_body_plan
        )[["_data"]],
        print_mock_gt(
            tfrmt_plan_default_body_plan
        )[["_data"]],
        # .col_plan_vars is a list of quosures and their environments would not match
        ignore_attr = ".col_plan_vars"
    )
})

test_that("print_mock_data() removes `value` when it exists in the input data", {
    data <- tidyr::crossing(
        label = c(
            "Intent-To-Treat (ITT)",
            "Safety",
            "Efficacy",
            "Complete Week 24",
            "Complete Study"
        ),
        column = c(
            "Placebo\n(N=XX)",
            "Xanomeline\nLow Dose\n(N=XX)",
            "Xanomeline\nHigh Dose\n(N=XX)",
            "Total\n(N=XXX)"
        ),
        param = c(
            "n",
            "percent"
        )
    ) |>
        dplyr::mutate(
            value_to_remove = 1
        )

    plan <- tfrmt(
        label = "label",
        column = "column",
        param = "param",
        value = "value_to_remove",
        title = "Summary of Populations",
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} ({percent}%)",
                    n = frmt("xx"),
                    percent = frmt("xxx")
                )
            )
        )
    )

    expect_message(
        print_mock_gt(
            plan,
            data
        ),
        "Removing `value_to_remove` from input data for mocking.",
        fixed = TRUE
    )

    expect_snapshot(
        print_mock_gt(
            plan,
            data
        )["_data"]
    )
})

test_that("cleaned_data_to_gt() works", {
    tfrmt <- tfrmt(
        # specify columns in the data
        group = group,
        label = label,
        column = time,
        param = param,
        value = value,
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                "gtdefault"
            )
        )
    )

    test_data <- tibble::tibble(
        label = c("Obs", "Lev", "Lev+5FU"),
        group = c("A", "A", "A"),
        `0` = c("630", "620", "608"),
        `1000` = c("372", "360", "425"),
        `2000` = c("256", "266", "328"),
        `3000` = c("11", "8", "14")
    )

    # when the input is a data.frame the output is a `gt_tbl`
    expect_s3_class(
        cleaned_data_to_gt(
            test_data,
            tfrmt,
            .unicode_ws = TRUE
        ),
        "gt_tbl"
    )

    expect_snapshot(
        cleaned_data_to_gt(
            test_data,
            tfrmt,
            .unicode_ws = TRUE
        )[["_data"]]
    )
})

test_that("cleaned_data_to_gt() renders markdown in title and subtitle", {
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~group  , ~label  , ~column , ~param , ~val ,
        "mygrp" , "mylbl" , "col1"  , "prm"  ,    1 ,
        "mygrp" , "mylbl" , "col2"  , "prm"  ,    2
    )
    # nolint end: commas_linter
    tfrmt_md <- tfrmt(
        group = "group",
        label = "label",
        param = "param",
        column = "column",
        value = "val",
        title = "Study ABC-123<br>Protocol Amendment 2",
        subtitle = "Population: **ITT**",
        body_plan = body_plan(
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                frmt("x.xx")
            )
        )
    )

    gt_result <- cleaned_data_to_gt(test_data, tfrmt_md, .unicode_ws = TRUE)

    expect_s3_class(gt_result$`_heading`$title, "from_markdown")
    expect_s3_class(gt_result$`_heading`$subtitle, "from_markdown")

    expect_identical(
        as.character(gt_result$`_heading`$title),
        "Study ABC-123<br>Protocol Amendment 2"
    )
    expect_identical(
        as.character(gt_result$`_heading`$subtitle),
        "Population: **ITT**"
    )
})

test_that("cleaned_data_to_gt.list() works", {
    tfrmt <- tfrmt(
        # specify columns in the data
        group = group,
        label = label,
        column = time,
        param = param,
        value = value,
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                "gtdefault"
            )
        )
    )

    test_data <- tibble::tibble(
        label = c("Obs", "Lev", "Lev+5FU"),
        group = c("A", "A", "A"),
        `0` = c("630", "620", "608"),
        `1000` = c("372", "360", "425"),
        `2000` = c("256", "266", "328"),
        `3000` = c("11", "8", "14")
    )

    test_data2 <- tibble::tibble(
        label = c("Obs2", "Lev2", "Lev+5FU"),
        group = c("B", "B", "B"),
        `0` = c("631", "621", "609"),
        `1000` = c("373", "361", "426"),
        `2000` = c("257", "267", "329"),
        `3000` = c("12", "9", "15")
    )

    # when the input is a list the output is a `gt_group`
    expect_s3_class(
        cleaned_tables <- cleaned_data_to_gt(
            list(
                test_data,
                test_data2
            ),
            tfrmt,
            .unicode_ws = TRUE
        ),
        "gt_group"
    )

    expect_length(
        cleaned_tables$gt_tbls$gt_tbl,
        2
    )

    expect_snapshot(
        cleaned_tables$gt_tbls$gt_tbl[[1]][["_data"]]
    )

    expect_snapshot(
        cleaned_tables$gt_tbls$gt_tbl[[2]][["_data"]]
    )
})

test_that("cleaned_data_to_gt() with page_plan & note location in subtitle", {
    # Create the original data frame
    original_data <- tibble::tibble(
        Group = rep(c("Age (y)", "Sex"), c(3, 3)),
        Label = rep("n", 6),
        Column = rep(c("Placebo", "Treatment", "Total"), times = 2),
        Param = rep("n", 6),
        Value = c(12, 14, 31, 20, 32, 18)
    ) |>
        dplyr::mutate(
            ord1 = dplyr::if_else(Group == "Age (y)", 1, 2)
        )

    # Duplicate the data and add the `by group` column
    data_101 <- original_data |>
        dplyr::mutate(
            `by group` = "101"
        )
    data_102 <- original_data |>
        dplyr::mutate(
            `by group` = "102"
        )

    # Combine the two data frames
    data <- dplyr::bind_rows(data_101, data_102)

    # Create mock big Ns
    big_ns <- data |>
        dplyr::group_by(
            `by group`,
            Column
        ) |>
        dplyr::summarise(
            Value = sum(Value)
        ) |>
        dplyr::mutate(
            Param = "bigN"
        ) |>
        dplyr::filter(
            `by group` == "101"
        ) |>
        dplyr::ungroup()

    data <- data |>
        dplyr::bind_rows(
            big_ns
        ) |>
        dplyr::arrange(
            dplyr::desc(
                Group
            )
        )

    # Define the tfrmt object with two grouping variables and a page_plan
    # note location in subtitle
    tfrmt_two_groups <- tfrmt(
        group = c(`by group`, Group),
        label = Label,
        column = Column,
        value = Value,
        param = Param,
        title = "Title **bold**",
        body_plan = body_plan(
            frmt_structure(
                label_val = "n",
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(
                    post_space = " "
                )
            )
        ),
        page_plan = page_plan(
            page_structure(
                group_val = list(
                    `by group` = ".default"
                )
            ),
            note_loc = "subtitle"
        ),
        big_n = big_n_structure(
            param_val = "bigN"
        ),
        col_plan = col_plan(
            -`by group`
        )
    )

    expect_no_error(
        gt_tables <- data |>
            apply_tfrmt(
                tfrmt_two_groups,
                mock = FALSE
            ) |>
            cleaned_data_to_gt(
                tfrmt_two_groups,
                .unicode_ws = TRUE
            )
    )

    # confirm note is located in subtitle
    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$subtitle,
        gt::md("by group: 101")
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[2]]$`_heading`$subtitle,
        gt::md("by group: 102")
    )

    # confirm title is rendered as markdown
    expect_s3_class(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        "from_markdown"
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        gt::md("Title **bold**")
    )

    # change note location to preheader
    tfrmt_two_groups$page_plan$note_loc <- "preheader"

    expect_no_error(
        gt_tables <- data |>
            apply_tfrmt(
                tfrmt_two_groups,
                mock = FALSE
            ) |>
            cleaned_data_to_gt(
                tfrmt_two_groups,
                .unicode_ws = TRUE
            )
    )

    # confirm note is located in preheader
    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$preheader,
        "by group: 101"
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[2]]$`_heading`$preheader,
        "by group: 102"
    )

    # confirm title is still rendered as markdown when note_loc is preheader
    expect_s3_class(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        "from_markdown"
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        gt::md("Title **bold**")
    )

    # change note location to source_note
    tfrmt_two_groups$page_plan$note_loc <- "source_note"

    expect_no_error(
        gt_tables <- data |>
            apply_tfrmt(
                tfrmt_two_groups,
                mock = FALSE
            ) |>
            cleaned_data_to_gt(
                tfrmt_two_groups,
                .unicode_ws = TRUE
            )
    )

    # confirm note is located in source_note
    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_source_notes`[[1]],
        gt::md("by group: 101")
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[2]]$`_source_notes`[[1]],
        gt::md("by group: 102")
    )

    # confirm title is rendered as markdown when note_loc is source_note
    expect_s3_class(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        "from_markdown"
    )

    expect_identical(
        gt_tables$gt_tbls$gt_tbl[[1]]$`_heading`$title,
        gt::md("Title **bold**")
    )
})

test_that("cleaned_data_to_gt() with col_style_plan", {
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~g1   , ~g2  , ~one       , ~param   , ~column , ~value  ,
        "G1"  , "g3" , "n (%)"    , "n"      , "trt1"  , 12      ,
        "G1"  , "g3" , "n (%)"    , "pct"    , "trt1"  , 34      ,
        "G2_" , "g3" , "mean"     , "mean"   , "trt1"  , 12.3    ,
        "G2_" , "g3" , "sd"       , "sd"     , "trt1"  ,  4.34   ,
        "G2_" , "g3" , "median"   , "median" , "trt1"  , 14      ,
        "G3"  , "g3" , "(q1, q3)" , "q1"     , "trt1"  , 10      ,
        "G3"  , "g3" , "(q1, q3)" , "q3"     , "trt1"  , 20      ,
        "G1"  , "g3" , "n (%)"    , "n"      , "trt2"  , 24      ,
        "G1"  , "g3" , "n (%)"    , "pct"    , "trt2"  , 58      ,
        "G2_" , "g3" , "mean"     , "mean"   , "trt2"  , 15.4    ,
        "G2_" , "g3" , "sd"       , "sd"     , "trt2"  ,  8.25   ,
        "G2_" , "g3" , "median"   , "median" , "trt2"  , 16      ,
        "G3"  , "g3" , "(q1, q3)" , "q1"     , "trt2"  , 22      ,
        "G3"  , "g3" , "(q1, q3)" , "q3"     , "trt2"  , 22      ,
        "G1"  , "g3" , "mean"     , "pval"   , "four"  ,  0.0001
    )
    # nolint end

    plan <- tfrmt(
        label = one,
        group = c(g1, g2),
        column = vars(column),
        value = value,
        param = param,
        sorting_cols = c(g1, g2),
        body_plan = body_plan(
            frmt_structure(
                frmt("xx.xx")
            ),
            frmt_structure(
                label_val = "n (%)",
                frmt_combine(
                    "{n} ({pct}%)",
                    n = frmt("x"),
                    pct = frmt("xx.x")
                )
            ),
            frmt_structure(
                label_val = "(q1, q3)",
                frmt_combine(
                    "({q1}, {q3})",
                    q1 = frmt("xx"),
                    q3 = frmt("xx")
                )
            ),
            frmt_structure(
                pval = frmt_when(
                    "<.001" ~ "<.001",
                    TRUE ~ frmt("x.xxx")
                )
            )
        ),
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = list(g1 = "G1"),
                element_block = element_block(post_space = "----")
            ),
            row_grp_structure(
                group_val = list(g1 = "G2_"),
                element_block = element_block(post_space = "----")
            ),
            label_loc = element_row_grp_loc(
                location = "spanning"
            )
        ),
        col_style_plan = col_style_plan(
            col_style_structure(
                align = "right",
                col = g1
            ),
            col_style_structure(
                align = "right",
                col = one
            ),
            col_style_structure(
                align = "right",
                width = 4,
                col = vars(
                    starts_with(
                        "trt"
                    )
                )
            ),
            col_style_structure(
                align = "left",
                col = trt1
            ),
            col_style_structure(
                width = 10,
                col = four
            )
        )
    )

    # apply_col_style_plan() handles the alignment -> we snapshot the data and
    # not a gt property
    expect_snapshot(
        test_data |>
            apply_tfrmt(
                plan,
                mock = FALSE
            ) |>
            cleaned_data_to_gt(
                plan,
                .unicode_ws = TRUE
            ) |>
            purrr::pluck(
                "_data"
            )
    )
})

test_that("cleaned_data_to_gt() with row_grp_plan and location = 'column'", {
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~column , ~val , ~ord ,
        "d"   , "c"   , "n"  , "n"  ,       1 ,    1 ,    1 ,
        "a"   , "b"   , "m"  , "n"  ,       1 ,    2 ,    2 ,
        "q"   , "v"   , "s"  , "n"  ,       1 ,    3 ,    3 ,
        "b"   , "p"   , "e"  , "n"  ,       1 ,    4 ,    4
    )
    # nolint end

    tfrmt_plan <- tfrmt(
        group = c(grp1, grp2),
        label = lbl,
        column = column,
        value = val,
        param = prm,
        sorting_cols = ord,
        col_plan = col_plan(-ord),
        body_plan = body_plan(
            frmt_structure(
                frmt("x")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "column"
            )
        )
    )

    expect_snapshot(
        test_data |>
            apply_tfrmt(
                tfrmt_plan,
                mock = FALSE
            ) |>
            cleaned_data_to_gt(
                tfrmt_plan,
                .unicode_ws = TRUE
            ) |>
            purrr::pluck(
                "_data"
            )
    )
})

test_that("spanner_runs() makes one spanner per run of columns under the same parents", {
    d <- .tlang_delim
    col_names <- c(
        "lbl",
        paste("Group 1", "NA", "N", sep = d),
        paste("Group 1", "95 % CI", "LL", sep = d),
        paste("Group 1", "95 % CI", "UL", sep = d),
        paste("Group 2", "NA", "N", sep = d),
        paste("Group 2", "95 % CI", "LL", sep = d),
        paste("Group 2", "95 % CI", "UL", sep = d)
    )

    runs <- spanner_runs(col_names)

    # deepest level first; "NA" labels get no spanner
    expect_identical(runs$level, c(2L, 2L, 1L, 1L))
    expect_identical(runs$label, c("95 % CI", "95 % CI", "Group 1", "Group 2"))
    expect_identical(
        runs$set,
        list(col_names[3:4], col_names[6:7], col_names[2:4], col_names[5:7])
    )
    # first spanner with a label keeps the label as its id
    expect_identical(runs$id[c(1, 3, 4)], c("95 % CI", "Group 1", "Group 2"))
    expect_identical(runs$id[2], paste0("95 % CI", .spanner_id_sep, "1"))

    # a non-spanning column between columns with the same spanner splits it
    split_names <- c(
        paste("Group 1", "N", sep = d),
        "lbl",
        paste("Group 1", "n", sep = d)
    )
    split_runs <- spanner_runs(split_names)
    expect_identical(split_runs$label, c("Group 1", "Group 1"))
    expect_identical(split_runs$set, list(split_names[1], split_names[3]))

    # the same label under an "NA" parent and a real parent
    na_parent_names <- c(
        paste("NA", "95 % CI", "LL", sep = d),
        paste("NA", "95 % CI", "UL", sep = d),
        paste("Group 1", "95 % CI", "LL", sep = d)
    )
    na_parent_runs <- spanner_runs(na_parent_names)
    expect_identical(na_parent_runs$label, c("95 % CI", "95 % CI", "Group 1"))
    expect_identical(
        na_parent_runs$set,
        list(na_parent_names[1:2], na_parent_names[3], na_parent_names[3])
    )

    # no spanning columns
    expect_identical(nrow(spanner_runs(c("lbl", "N", "n"))), 0L)
})

test_that("print_to_gt() keeps column order with repeated spanner labels", {
    # nolint start: commas_linter
    sample_df <- tidyr::crossing(
        lbl = c("Test 1", "Test 2"),
        tibble::tribble(
            ~grp      , ~ci       , ~stat      , ~param ,
            "Group 1" , "95 % CI" , "LL"       , "ll"   ,
            "Group 1" , "95 % CI" , "UL"       , "ul"   ,
            "Group 1" , NA        , "Estimate" , "est"  ,
            "Group 2" , "95 % CI" , "LL"       , "ll"   ,
            "Group 2" , "95 % CI" , "UL"       , "ul"   ,
            "Group 2" , NA        , "Estimate" , "est"
        )
    ) %>%
        dplyr::mutate(value = seq_len(dplyr::n()))
    # nolint end

    # CI columns first in each group: when the CI spanners were merged, this
    # both reordered the columns and drew each group spanner twice
    sample_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, ci, stat),
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                frmt("xx")
            )
        ),
        col_plan = col_plan(
            lbl,
            span_structure(grp = "Group 1", ci = "95 % CI", stat = c(LL, UL)),
            span_structure(grp = "Group 1", stat = Estimate),
            span_structure(grp = "Group 2", ci = "95 % CI", stat = c(LL, UL)),
            span_structure(grp = "Group 2", stat = Estimate)
        )
    )

    gt_out <- print_to_gt(sample_tfrmt, sample_df)

    d <- .tlang_delim
    vars <- setdiff(gt_out[["_boxhead"]]$var, "..tfrmt_row_grp_lbl")
    expect_identical(
        vars,
        c(
            "lbl",
            paste("Group 1", "95 % CI", "LL", sep = d),
            paste("Group 1", "95 % CI", "UL", sep = d),
            paste("Group 1", "NA", "Estimate", sep = d),
            paste("Group 2", "95 % CI", "LL", sep = d),
            paste("Group 2", "95 % CI", "UL", sep = d),
            paste("Group 2", "NA", "Estimate", sep = d)
        )
    )

    spanners <- gt_out[["_spanners"]]
    spanner_labels <- purrr::map_chr(spanners$spanner_label, as.character)
    expect_identical(
        spanner_labels,
        c("95 % CI", "95 % CI", "Group 1", "Group 2")
    )
    expect_identical(spanners$spanner_level, c(1L, 1L, 2L, 2L))
    # every spanner covers adjacent columns, so no parent is drawn twice
    expect_true(all(purrr::map_lgl(
        spanners$vars,
        ~ all(diff(match(.x, vars)) == 1)
    )))
})

test_that("print_to_gt() handles spanner labels matching a column or containing newlines", {
    sample_df <- tibble::tribble(
        ~lbl, ~grp, ~stat, ~param, ~value,
        "x", "lbl", "n", "n", 1,
        "x", "lbl", "pct", "pct", 2,
        "x", "Placebo\n(N=86)", "n", "n", 3
    )
    sample_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, stat),
        param = param,
        value = value,
        body_plan = body_plan(frmt_structure(frmt("xx")))
    )

    gt_out <- print_to_gt(sample_tfrmt, sample_df)

    # a spanner labelled like the "lbl" column needs its own id
    expect_identical(
        gt_out[["_spanners"]]$spanner_id,
        c(paste0("lbl", .spanner_id_sep, "1"), "Placebo\n(N=86)")
    )
    # lowest level labels drop the spanning labels, even with a "\n" in them
    col_labels <- purrr::map_chr(gt_out[["_boxhead"]]$column_label, as.character)
    expect_identical(col_labels[1:4], c("lbl", "n", "pct", "n"))
})

test_that("print_to_gt() keeps repeated mid-level spanners under their parents (#637)", {
    # nolint start: commas_linter
    sample_df <- tibble::tribble(
        ~row_label , ~trt      , ~sex_trt         , ~stat , ~param , ~value ,
        "Subjects" , "Active"  , "Active_Female"  , "n"   , "val"  ,     40 ,
        "Subjects" , "Active"  , "Active_Female"  , "pct" , "val"  ,   47.1 ,
        "Subjects" , "Active"  , "Active_Male"    , "n"   , "val"  ,     45 ,
        "Subjects" , "Active"  , "Active_Male"    , "pct" , "val"  ,   52.9 ,
        "Subjects" , "Placebo" , "Placebo_Female" , "n"   , "val"  ,     38 ,
        "Subjects" , "Placebo" , "Placebo_Female" , "pct" , "val"  ,   50.7 ,
        "Subjects" , "Placebo" , "Placebo_Male"   , "n"   , "val"  ,     37 ,
        "Subjects" , "Placebo" , "Placebo_Male"   , "pct" , "val"  ,   49.3
    )
    # nolint end

    sample_tfrmt <- tfrmt(
        label = "row_label",
        column = c(trt, sex_trt, stat),
        param = "param",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                val = frmt("xx.x")
            )
        ),
        col_plan = col_plan(
            span_structure(
                trt = "Active",
                sex_trt = c("Female" = "Active_Female", "Male" = "Active_Male"),
                stat = c(n, pct)
            ),
            span_structure(
                trt = "Placebo",
                sex_trt = c("Female" = "Placebo_Female", "Male" = "Placebo_Male"),
                stat = c(n, pct)
            )
        )
    )

    gt_out <- print_to_gt(sample_tfrmt, sample_df)

    # treatment first, then sex, as in the col_plan
    d <- .tlang_delim
    expected_cols <- paste(
        rep(c("Active", "Placebo"), each = 4),
        rep(rep(c("Female", "Male"), each = 2), times = 2),
        rep(c("n", "pct"), times = 4),
        sep = d
    )
    vars <- setdiff(
        gt_out[["_boxhead"]]$var,
        c("row_label", "..tfrmt_row_grp_lbl")
    )
    expect_identical(vars, expected_cols)

    # a Female and a Male spanner under each treatment, each treatment once
    spanners <- gt_out[["_spanners"]]
    expect_identical(
        purrr::map_chr(spanners$spanner_label, as.character),
        c("Female", "Male", "Female", "Male", "Active", "Placebo")
    )
    expect_identical(spanners$spanner_level, c(1L, 1L, 1L, 1L, 2L, 2L))
    expect_identical(
        spanners$vars,
        list(
            expected_cols[1:2],
            expected_cols[3:4],
            expected_cols[5:6],
            expected_cols[7:8],
            expected_cols[1:4],
            expected_cols[5:8]
        )
    )
})
