test_that("Testing error messages for missing argument col_style_structure", {
    expect_error(
        tfrmt(
            # specify columns in the data
            group = c(rowlbl1, grp),
            label = rowlbl2,
            column = column,
            param = param,
            value = value,
            sorting_cols = c(ord1, ord2),
            # specify value formatting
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
                ),
                frmt_structure(
                    label_val = "n",
                    frmt("xxx")
                ),
                frmt_structure(
                    label_val = c("Mean", "Median", "Min", "Max"),
                    frmt("xxx.x")
                ),
                frmt_structure(
                    label_val = "SD",
                    frmt("xxx.xx")
                ),
                frmt_structure(
                    p = frmt("")
                ),
                frmt_structure(
                    label_val = c("n", "<65 yrs", "<12 months", "<25"),
                    p = frmt_when(
                        ">0.99" ~ ">0.99",
                        "<0.001" ~ "<0.001",
                        TRUE ~ frmt("x.xxx", missing = "")
                    )
                )
            ),
            # remove extra cols
            col_plan = col_plan(-grp, -starts_with("ord")),
            # Specify column styling plan
            col_style_plan = col_style_plan(
                col_style_structure(
                    align = c(".", ",", " ")
                )
            ),

            # Specify row group plan
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(post_space = " ")
                ),
                label_loc = element_row_grp_loc(
                    location = "column"
                )
            )
        ),
        "Column element is missing from col_style_structure[.] Note: col here refers to the values within the column variable in your data, rather than the variable name itself"
    )
})


test_that("Testing error message for invalid input to plan parameters, specifically for col_style_plan", {
    expect_error(
        # create tfrmt object
        tfrmt_object <- tfrmt(
            label = label,
            column = column,
            param = param,
            value = value,
            sorting_cols = c(ord),
            col_plan = col_plan(-ord),
            body_plan = body_plan(
                frmt_structure(
                    frmt("xx", missing = " ")
                ),
                frmt_structure(
                    frmt_combine(
                        "{mean} ({sd})",
                        mean = frmt("xx.x"),
                        sd = frmt("xx.xx"),
                        missing = " "
                    )
                ),
                frmt_structure(
                    pval = frmt_when(
                        ">0.99" ~ ">0.99",
                        "<0.001" ~ "<0.001",
                        "<0.05" ~ frmt("x.xxx*"),
                        TRUE ~ frmt("x.xxx", missing = "")
                    )
                )
            ),
            # col_style_structure() supplied to col_style_plan param instead of col_style_plan() funciton
            col_style_plan = col_style_structure(
                col = `p-value`,
                align = ".",
                type = "char"
            )
        ),
        "Invalid input supplied to the `col_style_plan` parameter. Please supply a `col_style_plan()`.",
        fixed = TRUE
    )
})


test_that("Testing error message for invalid input to big_n parameter", {
    expect_error(
        # create tfrmt object
        tfrmt_object <- tfrmt(
            group = Group,
            label = Label,
            column = Column,
            value = Value,
            param = Param,
            sorting_cols = c(ord1, ord2),
            body_plan = body_plan(
                frmt_structure(
                    frmt_combine(
                        "{n} {pct}",
                        n = frmt("X"),
                        pct = frmt("(xx.x%)", missing = " ")
                    )
                ),
                frmt_structure(
                    group_val = "Age (y)",
                    label_val = "Mean (SD)",
                    frmt_combine(
                        "{mean} ({sd})",
                        mean = frmt("XX.X"),
                        sd = frmt("x.xx")
                    )
                ),
                frmt_structure(
                    label_val = "n",
                    frmt("xx")
                )
            ),
            col_plan = col_plan(
                everything(),
                -starts_with("ord"),
                "Total"
            ),
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(
                        post_space = " "
                    )
                )
            ),
            # col_plan() supplied to big_n parameter instead of big_n_structure() function
            big_n = col_plan()
        ),
        "Invalid input supplied to the `big_n` parameter. Please supply a `big_n_structure()`.",
        fixed = TRUE
    )
})

test_that("Testing error for invalid col_style_structure with row_grp_plan when location is not column", {
    # When a non-first group variable appears in col_style_structure cols
    # and row_grp_plan location is not "column", it should abort
    expect_error(
        tfrmt(
            group = c(rowlbl1, grp),
            label = rowlbl2,
            column = column,
            param = param,
            value = value,
            sorting_cols = c(ord1, ord2),
            body_plan = body_plan(
                frmt_structure(
                    frmt("xxx")
                )
            ),
            col_style_plan = col_style_plan(
                col_style_structure(
                    col = grp,
                    align = c(".", ",", " ")
                )
            ),
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(post_space = " ")
                ),
                label_loc = element_row_grp_loc(
                    location = "indented"
                )
            )
        ),
        class = "_tfrmt_invalid_row_grp_col_style_plan"
    )
})


test_that("No error for col_style_structure with row_grp_plan when location is column", {
    # When location is "column", having group vars in col_style_structure is valid
    expect_no_error(
        tfrmt(
            group = c(rowlbl1, grp),
            label = rowlbl2,
            column = column,
            param = param,
            value = value,
            sorting_cols = c(ord1, ord2),
            body_plan = body_plan(
                frmt_structure(
                    frmt("xxx")
                )
            ),
            col_style_plan = col_style_plan(
                col_style_structure(
                    col = grp,
                    align = c(".", ",", " ")
                )
            ),
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(
                        post_space = " "
                    )
                ),
                label_loc = element_row_grp_loc(
                    location = "column"
                )
            )
        )
    )
})


test_that("Error message for invalid col_style_structure includes group details", {
    # Verify the error message contains information about the invalid groups
    expect_error(
        tfrmt(
            group = c(rowlbl1, grp),
            label = rowlbl2,
            column = column,
            param = param,
            value = value,
            sorting_cols = c(ord1, ord2),
            body_plan = body_plan(
                frmt_structure(
                    frmt("xxx")
                )
            ),
            col_style_plan = col_style_plan(
                col_style_structure(
                    col = grp,
                    align = c(".", ",", " ")
                )
            ),
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(
                        post_space = " "
                    )
                ),
                label_loc = element_row_grp_loc(
                    location = "spanning"
                )
            )
        ),
        "Invalid col_style_structure in row_grp_plan"
    )
})

test_that("element_row_grp_loc() validates column_grps", {
    expect_error(
        element_row_grp_loc("indented", column_grps = "grp1"),
        "can only be used when `location = \"mixed\"`",
        fixed = TRUE,
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_error(
        element_row_grp_loc("column", column_grps = "grp1"),
        "can only be used when `location = \"mixed\"`",
        fixed = TRUE,
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_error(
        element_row_grp_loc("mixed"),
        "`column_grps` must be supplied",
        fixed = TRUE,
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_error(
        element_row_grp_loc("mixed", column_grps = 2),
        "must be a character vector",
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )

    mk_tfrmt <- function(label_loc, ...) {
        tfrmt(
            group = c(grp1, grp2, grp3),
            label = lbl,
            row_grp_plan = row_grp_plan(label_loc = label_loc),
            ...
        )
    }

    expect_error(
        mk_tfrmt(element_row_grp_loc("mixed", column_grps = "foo")),
        "Not found in `group`: foo",
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_error(
        mk_tfrmt(
            element_row_grp_loc("mixed", column_grps = c("grp1", "grp2", "grp3"))
        ),
        "Use `element_row_grp_loc(location = \"column\")` instead",
        fixed = TRUE,
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_error(
        mk_tfrmt(element_row_grp_loc("mixed", column_grps = "grp2")),
        "must be the leading levels",
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    # every column group nested under an indented group is reported
    expect_error(
        mk_tfrmt(element_row_grp_loc("mixed", column_grps = c("grp2", "grp3"))),
        "nested under an indented group: grp2, grp3",
        class = "_tfrmt_invalid_row_grp_loc_grps"
    )
    expect_no_error(
        mk_tfrmt(
            element_row_grp_loc("mixed", column_grps = c("grp1", "grp2"))
        )
    )

    # col_style_plan may only target groups that keep their own column
    expect_error(
        mk_tfrmt(
            element_row_grp_loc("mixed", column_grps = "grp1"),
            col_style_plan = col_style_plan(
                col_style_structure(col = "grp2", align = "left")
            )
        ),
        class = "_tfrmt_invalid_row_grp_col_style_plan"
    )
    expect_no_error(
        mk_tfrmt(
            element_row_grp_loc("mixed", column_grps = "grp1"),
            col_style_plan = col_style_plan(
                col_style_structure(col = "grp1", align = "left")
            )
        )
    )
    # only the groups without their own column are reported
    expect_error(
        mk_tfrmt(
            element_row_grp_loc("mixed", column_grps = "grp1"),
            col_style_plan = col_style_plan(
                col_style_structure(col = c(grp1, grp2), align = "left")
            )
        ),
        "`col` value: grp2
",
        fixed = TRUE,
        class = "_tfrmt_invalid_row_grp_col_style_plan"
    )
    # "column" still allows col_style_plan on any group
    expect_no_error(
        mk_tfrmt(
            element_row_grp_loc("column"),
            col_style_plan = col_style_plan(
                col_style_structure(col = "grp2", align = "left")
            )
        )
    )
})
