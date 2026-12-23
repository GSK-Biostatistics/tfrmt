test_that("applying footnote plan", {
    # set up data
    es_data <- tibble::tibble(
        rowlbl1 = c(
            rep("Completion Status", 12),
            rep("Primary reason for withdrawal", 28)
        ),
        rowlbl2 = c(
            rep("Completed", 4),
            rep("Adverse Event", 4),
            rep("Unknown", 4),
            rep("Adverse Event", 4),
            rep("Lost to follow-up", 4),
            rep("Protocol violation", 4),
            rep("Subject decided to withdraw", 4),
            rep("Protocol Violation", 4),
            rep("Pre-Operative Dose[1]", 4),
            rep("Other", 4)
        ),
        param = c(rep(c("n", "n", "pct", "pct"), 10)),
        trt = c(rep(c("Placebo", "Treatment"), 20)),
        # fmt: skip
        value = c(
            24, 19, 2400 / 48, 1900 / 38, 5, 1, 500 / 48, 100 / 38, 19, 18,
            1900 / 48, 1800 / 38, 1, 1, 100 / 48, 100 / 38, 0, 0, 0, 0, 0, 0, 0,
            0, 1, 1, 100 / 48, 100 / 38, 1, 4, 100 / 48, 400 / 38, 1, 0,
            100 / 48, 0, 2, 3, 200 / 48, 300 / 38
        )
    )

    gt_start <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = trt,
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "spanning")
        )
    ) %>%
        print_to_gt(es_data)

    # no footnote plan ###########################################################

    tfrmt1 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = trt,
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "column")
        )
    )

    gt1 <- apply_footnote_plan(gt_start, tfrmt1, list())

    expect_identical(nrow(gt1$`_footnotes`), 0L)

    # source footnote #################################################################

    tfrmt2 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = trt,
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "column")
        ),
        footnote_plan = footnote_plan(
            footnote_structure("Source Note"),
            marks = "letters"
        )
    )

    gt2 <- apply_footnote_plan(
        gt_start,
        tfrmt2,
        list(list(col = NULL, spanning = FALSE, note = "Source Note"))
    )

    expect_identical(gt2$`_footnotes`$footnotes, list("Source Note"))

    # column footnote ##################################################################

    tfrmt3 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = trt,
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),
        footnote_plan = footnote_plan(
            footnote_structure("Test footnote 2", column_val = "Placebo"),
            marks = "letters"
        )
    )

    gt3 <- apply_footnote_plan(
        gt_start,
        tfrmt3,
        list(list(col = "Placebo", spanning = FALSE, note = "Test foontote 2"))
    )
    expect_identical(nrow(gt3$`_footnotes`), 1L)

    # spanner footnote ##################################################################

    es_data2 <- es_data %>%
        dplyr::mutate(
            col2 = "Treatment column"
        )

    gt_start2 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = c(col2, trt),
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "column")
        )
    ) %>%
        print_to_gt(es_data2)

    tfrmt4 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = c(col2, trt),
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "column")
        ),
        footnote_plan = footnote_plan(
            footnote_structure(
                "Test footnote 3",
                column_val = list(col2 = "Treatment column")
            ),
            marks = "numbers"
        )
    )

    gt4 <- apply_footnote_plan(
        gt_start2,
        tfrmt4,
        list(list(
            col = "Treatment column",
            spanning = TRUE,
            span_cols = paste(
                "Treatment column",
                c("Placebo", "Treatment"),
                sep = .tlang_delim
            ),
            span_level = 1L,
            note = "Test foontote 3"
        ))
    )
    expect_identical(nrow(gt4$`_footnotes`), 1L)

    # body footnote ##################################################################

    tfrmt5 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = trt,
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),
        footnote_plan = footnote_plan(
            footnote_structure(
                "Test footnote 2",
                column_val = "Placebo",
                label_val = "Adverse Event",
                group_val = "Completion Status"
            ),
            marks = "letters"
        )
    )

    gt5 <- apply_footnote_plan(
        gt_start,
        tfrmt5,
        list(list(
            col = "Placebo",
            spanning = TRUE,
            row = 1,
            note = "Test foontote 2"
        ))
    )
    expect_identical(nrow(gt5$`_footnotes`), 1L)

    # stub footnote ##################################################################
    tfrmt6 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = c(trt),
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(location = "column")
        ),
        footnote_plan = footnote_plan(
            footnote_structure("Test footnote", label_val = "Adverse Event"),
            marks = "letters"
        )
    )

    gt6 <- apply_footnote_plan(
        gt_start,
        tfrmt6,
        list(list(
            col = "rowlbl2",
            spanning = FALSE,
            row = c(1, 2),
            note = "Test foontote"
        ))
    )
    expect_identical(nrow(gt6$`_footnotes`), 2L)

    # group footnote ##################################################################

    tfrmt7 <- tfrmt(
        # specify columns in the data
        group = c(rowlbl1),
        label = rowlbl2,
        column = c(trt),
        param = param,
        value = value,
        # set formatting for values
        body_plan = body_plan(
            frmt_structure(
                frmt_combine(
                    "{n} {pct}",
                    n = frmt("xxx"),
                    pct = frmt_when(
                        "==100" ~ "",
                        "==0" ~ "",
                        TRUE ~ frmt("(xx.x %)")
                    )
                )
            )
        ),

        # Specify row group plan
        # Indent the rowlbl2
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            ),
            label_loc = element_row_grp_loc(
                location = "spanning"
            )
        ),
        footnote_plan = footnote_plan(
            footnote_structure(
                "Test footnote",
                group_val = "Completion Status"
            ),
            marks = "letters"
        )
    )

    gt7 <- apply_footnote_plan(
        gt_start,
        tfrmt7,
        list(list(
            col = "rowlbl1",
            spanning = FALSE,
            row = 1,
            note = "Test foontote"
        ))
    )
    expect_identical(nrow(gt7$`_footnotes`), 1L)
})


test_that("Check footnote order option works as expected", {
    # default marks_first
    tfrmt_ord <- tfrmt(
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
        ),
        footnote_plan = footnote_plan(
            footnote_structure("BMI: Body Mass Index"),
            footnote_structure(
                "Placebo drug + standard of care",
                column_val = "column2"
            ),
            footnote_structure("Source Note"),
            footnote_structure("label_1 footnote", label_val = "label_1"),
            marks = "numbers"
        )
    )

    suppressMessages({
        gt_out <- print_mock_gt(tfrmt_ord)
    })

    current_order_opt <- gt_out[["_options"]][["value"]][[1]]
    expect_identical(current_order_opt, "marks_first")

    # check the footnotes are all printed
    actual_fns <- gt_out$`_footnotes`$footnotes

    expected_fns <- c(
        "BMI: Body Mass Index",
        "Placebo drug + standard of care",
        "Source Note",
        "label_1 footnote"
    )

    expect_identical(
        as.character(actual_fns),
        expected_fns
    )

    # check preserve_order
    tfrmt_ord <- tfrmt_ord |>
        tfrmt(
            footnote_plan = footnote_plan(
                footnote_structure("BMI: Body Mass Index"),
                footnote_structure(
                    "Placebo drug + standard of care",
                    column_val = "column2"
                ),
                footnote_structure("Source Note"),
                footnote_structure("label_1 footnote", label_val = "label_1"),
                marks = "numbers",
                order = "preserve_order"
            )
        )

    suppressMessages({
        gt_out <- print_mock_gt(tfrmt_ord)
    })

    current_order_opt <- gt_out[["_options"]][["value"]][[1]]
    expect_identical(current_order_opt, "preserve_order")

    # check marks last
    tfrmt_ord <- tfrmt_ord |>
        tfrmt(
            footnote_plan = footnote_plan(
                footnote_structure("BMI: Body Mass Index"),
                footnote_structure(
                    "Placebo drug + standard of care",
                    column_val = "column2"
                ),
                footnote_structure("Source Note"),
                footnote_structure("label_1 footnote", label_val = "label_1"),
                marks = "numbers",
                order = "marks_last"
            )
        )

    suppressMessages({
        gt_out <- print_mock_gt(tfrmt_ord)
    })

    current_order_opt <- gt_out[["_options"]][["value"]][[1]]
    expect_identical(current_order_opt, "marks_last")
})

test_that("footnotes on a spanning label only attach to the spanners column_val selects", {
    # spanner id(s) each footnote was attached to, by footnote text
    footnote_targets <- function(gt_out) {
        fn <- gt_out$`_footnotes`
        fn <- fn[fn$locname == "columns_groups", ]
        split(fn$grpname, purrr::map_chr(fn$footnotes, ~ as.character(.x[[1]])))
    }
    sep <- .spanner_id_sep

    # same label under two parents
    # nolint start: commas_linter
    sample_df <- tidyr::crossing(
        lbl = "Test 1",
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

    sample_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, ci, stat),
        param = param,
        value = value,
        body_plan = body_plan(frmt_structure(frmt("xx"))),
        col_plan = col_plan(
            lbl,
            span_structure(grp = "Group 1", ci = "95 % CI", stat = c(LL, UL)),
            span_structure(grp = "Group 1", stat = Estimate),
            span_structure(grp = "Group 2", ci = "95 % CI", stat = c(LL, UL)),
            span_structure(grp = "Group 2", stat = Estimate)
        ),
        footnote_plan = footnote_plan(
            footnote_structure(
                "G1 CI",
                column_val = list(grp = "Group 1", ci = "95 % CI")
            ),
            footnote_structure("All CI", column_val = list(ci = "95 % CI")),
            footnote_structure("G2", column_val = list(grp = "Group 2"))
        )
    )

    targets <- footnote_targets(print_to_gt(sample_tfrmt, sample_df))
    expect_identical(targets$`G1 CI`, "95 % CI")
    expect_identical(targets$`All CI`, c("95 % CI", paste0("95 % CI", sep, "1")))
    expect_identical(targets$G2, "Group 2")

    # same label nested under itself: the footnote's level decides the spanner
    nested_df <- tibble::tribble(
        ~lbl, ~grp, ~sub, ~stat, ~param, ~value,
        "x", "Placebo", "Placebo", "n", "n", 1,
        "x", "Placebo", "Other", "n", "n", 2,
        "x", "Trt", "Placebo", "n", "n", 3
    )
    nested_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, sub, stat),
        param = param,
        value = value,
        body_plan = body_plan(frmt_structure(frmt("xx"))),
        footnote_plan = footnote_plan(
            footnote_structure("sub", column_val = list(sub = "Placebo")),
            footnote_structure("grp", column_val = list(grp = "Placebo"))
        )
    )

    targets <- footnote_targets(print_to_gt(nested_tfrmt, nested_df))
    # lower level spanners are added (and so numbered) first
    expect_identical(targets$sub, c("Placebo", paste0("Placebo", sep, "1")))
    expect_identical(targets$grp, paste0("Placebo", sep, "2"))

    # two values renamed to one spanner label: a footnote on either value
    # still reaches the shared spanner
    renamed_df <- tibble::tribble(
        ~lbl, ~grp, ~stat, ~param, ~value,
        "x", "Trt A", "n", "n", 1,
        "x", "Trt A", "pct", "pct", 2,
        "x", "Trt B", "n", "n", 3,
        "x", "Trt B", "pct", "pct", 4
    )
    renamed_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, stat),
        param = param,
        value = value,
        body_plan = body_plan(frmt_structure(frmt("xx"))),
        col_plan = col_plan(
            lbl,
            span_structure(grp = c(Active = "Trt A"), stat = n),
            span_structure(grp = c(Active = "Trt B"), stat = pct)
        ),
        footnote_plan = footnote_plan(
            footnote_structure("Trt A", column_val = list(grp = "Trt A"))
        )
    )

    targets <- footnote_targets(print_to_gt(renamed_tfrmt, renamed_df))
    expect_identical(targets$`Trt A`, c("Active", "Trt A"))
})

test_that("a spanning footnote that matches no spanner warns", {
    gt_start <- tibble::tibble(
        lbl = "Test 1",
        !!paste("Group 1", "N", sep = .tlang_delim) := "1"
    ) %>%
        gt::gt(rowname_col = "lbl") %>%
        format_gt_column_labels(.data = .[["_data"]])

    sample_tfrmt <- tfrmt(
        label = lbl,
        column = c(grp, stat),
        param = param,
        value = value,
        footnote_plan = footnote_plan(
            footnote_structure("Missing", column_val = list(grp = "Group 2"))
        )
    )

    expect_warning(
        gt_out <- apply_footnote_plan(
            gt_start,
            sample_tfrmt,
            list(list(
                col = "Group 2",
                spanning = TRUE,
                span_cols = paste("Group 2", "N", sep = .tlang_delim),
                span_level = 1L,
                note = "Missing"
            ))
        ),
        "No spanning column label found for the footnote \"Missing\""
    )
    expect_identical(nrow(gt_out$`_footnotes`), 0L)
})
