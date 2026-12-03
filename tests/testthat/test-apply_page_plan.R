test_that("Page plan with defined split", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp , ~lbl , ~prm , ~trt ,
        "A"  , "a"  , "n"  ,   22 ,
        "A"  , "b"  , "n"  ,   11 ,
        "B"  , "a"  , "n"  ,   24 ,
        "B"  , "b"  , "n"  ,   55 ,
        "C"  , "a"  , "n"  ,   12 ,
        "C"  , "b"  , "n"  ,   19 ,
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(group_val = "A")
    )

    auto_split <- apply_page_plan(df, my_page_plan, vars(grp), rlang::quo(lbl))
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp , ~lbl , ~prm , ~trt ,
            "A"  , "a"  , "n"  ,   22 ,
            "A"  , "b"  , "n"  ,   11
        ),
        tibble::tribble(
            ~grp , ~lbl , ~prm , ~trt ,
            "B"  , "a"  , "n"  ,   24 ,
            "B"  , "b"  , "n"  ,   55 ,
            "C"  , "a"  , "n"  ,   12 ,
            "C"  , "b"  , "n"  ,   19 ,
        )
        # nolint end
    )

    expect_identical(auto_split, man_split)
})


test_that("Page plan with grouped split", {
    # single grouping var
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp , ~lbl , ~prm , ~trt ,
        "A"  , "a"  , "n"  ,   22 ,
        "A"  , "b"  , "n"  ,   11 ,
        "B"  , "a"  , "n"  ,   24 ,
        "B"  , "b"  , "n"  ,   55 ,
        "C"  , "a"  , "n"  ,   12 ,
        "C"  , "b"  , "n"  ,   19 ,
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(group_val = ".default")
    )

    auto_split <- apply_page_plan(df, my_page_plan, vars(grp), rlang::quo(lbl))
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp , ~lbl , ~prm , ~trt ,
            "A"  , "a"  , "n"  ,   22 ,
            "A"  , "b"  , "n"  ,   11
        ),
        tibble::tribble(
            ~grp , ~lbl , ~prm , ~trt ,
            "B"  , "a"  , "n"  ,   24 ,
            "B"  , "b"  , "n"  ,   55
        ),
        tibble::tribble(
            ~grp , ~lbl , ~prm , ~trt ,
            "C"  , "a"  , "n"  ,   12 ,
            "C"  , "b"  , "n"  ,   19 ,
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c("grp: A", "grp: B", "grp: C")
    )
    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        "grp"
    )

    # multi grouping vars - 1 selected
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
        "A"   , "a"   , "n"  , "n"  ,   22 ,
        "A"   , "b"   , "n"  , "n"  ,   11 ,
        "B"   , "a"   , "n"  , "n"  ,   24 ,
        "B"   , "b"   , "n"  , "n"  ,   55 ,
        "C"   , "a"   , "n"  , "n"  ,   12 ,
        "C"   , "b"   , "n"  , "n"  ,   19 ,
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(group_val = list(grp2 = ".default"))
    )

    auto_split <- apply_page_plan(
        df,
        my_page_plan,
        vars(grp1, grp2),
        rlang::quo(lbl)
    )
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "a"   , "n"  , "n"  ,   22 ,
            "B"   , "a"   , "n"  , "n"  ,   24 ,
            "C"   , "a"   , "n"  , "n"  ,   12
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "b"   , "n"  , "n"  ,   11 ,
            "B"   , "b"   , "n"  , "n"  ,   55 ,
            "C"   , "b"   , "n"  , "n"  ,   19 ,
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c("grp2: a", "grp2: b")
    )

    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        "grp2"
    )

    # multi grouping vars - 2 selected
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
        "A"   , "a"   , "n"  , "n"  ,   22 ,
        "A"   , "b"   , "n"  , "n"  ,   11 ,
        "B"   , "a"   , "n"  , "n"  ,   24 ,
        "B"   , "b"   , "n"  , "n"  ,   55
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(group_val = ".default")
    )

    auto_split <- apply_page_plan(
        df,
        my_page_plan,
        vars(grp1, grp2),
        rlang::quo(lbl)
    )

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "a"   , "n"  , "n"  ,   22
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "b"   , "n"  , "n"  ,   11
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "B"   , "a"   , "n"  , "n"  ,   24
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "B"   , "b"   , "n"  , "n"  ,   55
        )
        # nolint end
    )
    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c(
            "grp1: A, grp2: a",
            "grp1: A, grp2: b",
            "grp1: B, grp2: a",
            "grp1: B, grp2: b"
        )
    )
    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        c("grp1", "grp2")
    )

    # multi grouping vars w/ lbl
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
        "A"   , "a"   , "n"   , "n"   ,   22 ,
        "A"   , "a"   , "pct" , "pct" ,   11 ,
        "A"   , "b"   , "n"   , "n"   ,   24 ,
        "A"   , "b"   , "pct" , "pct" ,   55
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(label_val = ".default")
    )

    auto_split <- apply_page_plan(
        df,
        my_page_plan,
        vars(grp1, grp2),
        rlang::quo(lbl)
    )
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "a"   , "n"  , "n"  ,   22 ,
            "A"   , "b"   , "n"  , "n"  ,   24
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
            "A"   , "a"   , "pct" , "pct" ,   11 ,
            "A"   , "b"   , "pct" , "pct" ,   55
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c("lbl: n", "lbl: pct")
    )
    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        "lbl"
    )

    # specific lbl value
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl   , ~prm  , ~trt ,
        "A"   , "a"   , "lbl1" , "n"   ,   22 ,
        "A"   , "b"   , "lbl1" , "pct" ,   11 ,
        "A"   , "a"   , "lbl2" , "n"   ,   34 ,
        "A"   , "b"   , "lbl2" , "pct" ,   65 ,
        "A"   , "c"   , "lbl1" , "n"   ,   97 ,
        "A"   , "d"   , "lbl1" , "pct" ,   23 ,
        "A"   , "c"   , "lbl2" , "n"   ,   34 ,
        "A"   , "d"   , "lbl2" , "pct" ,   42
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(label_val = "lbl1")
    )
    auto_split <- apply_page_plan(
        df,
        my_page_plan,
        vars(grp1, grp2),
        rlang::quo(lbl)
    )

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl   , ~prm  , ~trt ,
            "A"   , "a"   , "lbl1" , "n"   ,   22 ,
            "A"   , "b"   , "lbl1" , "pct" ,   11
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl   , ~prm  , ~trt ,
            "A"   , "a"   , "lbl2" , "n"   ,   34 ,
            "A"   , "b"   , "lbl2" , "pct" ,   65 ,
            "A"   , "c"   , "lbl1" , "n"   ,   97 ,
            "A"   , "d"   , "lbl1" , "pct" ,   23
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl   , ~prm  , ~trt ,
            "A"   , "c"   , "lbl2" , "n"   ,   34 ,
            "A"   , "d"   , "lbl2" , "pct" ,   42
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )
})


test_that("page plan with mix of defined & group splits", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
        "A"   , "a"   , "n"   , "n"   ,   22 ,
        "A"   , "a"   , "pct" , "pct" ,   11 ,
        "A"   , "b"   , "n"   , "n"   ,   44 ,
        "A"   , "b"   , "pct" , "pct" ,   22 ,
        "B"   , "a"   , "n"   , "n"   ,   54 ,
        "B"   , "a"   , "pct" , "pct" ,   67 ,
        "B"   , "b"   , "n"   , "n"   ,   72 ,
        "B"   , "b"   , "pct" , "pct" ,   12
    )
    # nolint end
    my_page_plan <- page_plan(
        page_structure(group_val = list(grp1 = ".default", grp2 = "a"))
    )

    auto_split <- apply_page_plan(
        df,
        my_page_plan,
        vars(grp1, grp2),
        rlang::quo(lbl)
    )

    ## CURRENT BEHAVIOR:
    # 1. split every level of grp1
    # 2. within 1, split after each consecutive set of grp2 ="a"

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
            "A"   , "a"   , "n"   , "n"   ,   22 ,
            "A"   , "a"   , "pct" , "pct" ,   11
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
            "A"   , "b"   , "n"   , "n"   ,   44 ,
            "A"   , "b"   , "pct" , "pct" ,   22
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
            "B"   , "a"   , "n"   , "n"   ,   54 ,
            "B"   , "a"   , "pct" , "pct" ,   67
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl  , ~prm  , ~trt ,
            "B"   , "b"   , "n"   , "n"   ,   72 ,
            "B"   , "b"   , "pct" , "pct" ,   12
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c("grp1: A", "grp1: A", "grp1: B", "grp1: B")
    )
    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        "grp1"
    )
})

test_that("page plan with multiple structures", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
        "A"   , "a"   , "n"  , "n"  ,   22 ,
        "A"   , "b"   , "n"  , "n"  ,   11 ,
        "A"   , "c"   , "n"  , "n"  ,   44 ,
        "B"   , "a"   , "n"  , "n"  ,   54 ,
        "B"   , "b"   , "n"  , "n"  ,   67 ,
        "B"   , "c"   , "n"  , "n"  ,   72
    )
    # nolint end

    # valid
    my_page_plan <- page_plan(
        page_structure(label_val = ".default"),
        page_structure(group_val = list(grp1 = ".default", grp2 = "a")),
        page_structure(group_val = list(grp2 = "b"))
    )

    expect_message(
        auto_split <- apply_page_plan(
            df,
            my_page_plan,
            vars(grp1, grp2),
            rlang::quo(lbl)
        ),
        paste(
            c(
                "`page_plan` contains multiple `page_structures` with values set to \".default\". ",
                "Only the last one specified will be used."
            ),
            collapse = "\n"
        )
    )

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "a"   , "n"  , "n"  ,   22
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "b"   , "n"  , "n"  ,   11
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "A"   , "c"   , "n"  , "n"  ,   44
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "B"   , "a"   , "n"  , "n"  ,   54
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "B"   , "b"   , "n"  , "n"  ,   67
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
            "B"   , "c"   , "n"  , "n"  ,   72
        )
        # nolint end
    )

    expect_equal(
        auto_split,
        man_split,
        ignore_attr = c(".page_note", ".page_grp_vars")
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c("grp1: A", "grp1: A", "grp1: A", "grp1: B", "grp1: B", "grp1: B")
    )
    expect_identical(
        attr(auto_split, ".page_grp_vars"),
        "grp1"
    )
})


test_that("Page plan with max_rows", {
    # one group - row_grp_plan label_loc = "indented"
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp , ~lbl , ~prm , ~trt ,
        "A"  , "a"  , "n"  ,   22 ,
        "A"  , "b"  , "n"  ,   11 ,
        "B"  , "a"  , "n"  ,   24 ,
        "B"  , "b"  , "n"  ,   55 ,
        "C"  , "a"  , "n"  ,   12 ,
        "C"  , "b"  , "n"  ,   19 ,
    ) %>%
        # nolint end
        tidyr::pivot_longer(
            trt,
            names_to = "column",
            values_to = "value"
        )

    mytfrmt <- tfrmt(
        group = "grp",
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        page_plan = page_plan(max_rows = 3)
    )

    auto_split <- apply_tfrmt(df, mytfrmt)
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~lbl  , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "A"   , NA   , TRUE                   ,
            "  a" , '22' , FALSE                  ,
            "  b" , '11' , FALSE
        ),
        tibble::tribble(
            ~lbl  , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "B"   , NA   , TRUE                   ,
            "  a" , '24' , FALSE                  ,
            "  b" , '55' , FALSE
        ),
        tibble::tribble(
            ~lbl  , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "C"   , NA   , TRUE                   ,
            "  a" , '12' , FALSE                  ,
            "  b" , '19' , FALSE
        )
        # nolint end
    )

    expect_equal(auto_split, man_split, ignore_attr = TRUE)

    # one group - row_grp_plan label_loc = "column"
    mytfrmt <- tfrmt(
        group = "grp",
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "column"
            )
        ),
        page_plan = page_plan(max_rows = 3)
    )
    auto_split <- apply_tfrmt(df, mytfrmt)
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp , ~lbl , ~trt ,
            "A"  , "a"  , '22' ,
            "A"  , "b"  , '11' ,
            "B"  , "a"  , '24' ,
        ),
        tibble::tribble(
            ~grp , ~lbl , ~trt ,
            "B"  , "b"  , '55' ,
            "C"  , "a"  , '12' ,
            "C"  , "b"  , '19' ,
        )
        # nolint end
    )
    expect_equal(auto_split, man_split, ignore_attr = TRUE)

    # two groups - row_grp_plan label_loc = "column"
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
        "AA"  , "A"   , "a"  , "n"  ,   22 ,
        "AA"  , "A"   , "b"  , "n"  ,   11 ,
        "AA"  , "B"   , "a"  , "n"  ,   24 ,
        "BB"  , "B"   , "b"  , "n"  ,   55 ,
        "BB"  , "C"   , "a"  , "n"  ,   12 ,
        "BB"  , "C"   , "b"  , "n"  ,   19 ,
    ) %>%
        # nolint end
        tidyr::pivot_longer(
            trt,
            names_to = "column",
            values_to = "value"
        )

    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "column"
            )
        ),
        page_plan = page_plan(max_rows = 3)
    )
    auto_split <- apply_tfrmt(df, mytfrmt)
    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~trt ,
            "AA"  , "A"   , "a"  , '22' ,
            "AA"  , "A"   , "b"  , '11' ,
            "AA"  , "B"   , "a"  , '24' ,
        ),
        tibble::tribble(
            ~grp1 , ~grp2 , ~lbl , ~trt ,
            "BB"  , "B"   , "b"  , '55' ,
            "BB"  , "C"   , "a"  , '12' ,
            "BB"  , "C"   , "b"  , '19' ,
        )
        # nolint end
    )
    expect_equal(auto_split, man_split, ignore_attr = TRUE)
})

test_that("Page plan with max_rows & group-level summary rows", {
    # nolint start: commas_linter
    dat_summ <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      , ~prm  , ~column , ~val ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "trt"   ,   34 ,
        "cat_2" , "cat_2"      , "cat_2"        , "pct" , "trt"   ,   43 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "trt"   ,   12 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "trt"   ,   76 ,
        "cat_3" , "cat_3"      , "cat_3"        , "pct" , "trt"   ,   56 ,
        "cat_3" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "trt"   ,   98 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "trt"   ,   11 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "trt"   ,    5 ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "pla"   ,   23 ,
        "cat_2" , "cat_2"      , "cat_2"        , "pct" , "pla"   ,   15 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "pla"   ,   73 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "pla"   ,   10 ,
        "cat_3" , "cat_3"      , "cat_3"        , "pct" , "pla"   ,   65 ,
        "cat_3" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "pla"   ,   78 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "pla"   ,   35 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "pla"   ,    8 ,
    )
    # nolint end
    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = page_plan(max_rows = 3)
    )
    auto_split <- apply_tfrmt(dat_summ, mytfrmt)

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label     , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_1"       , "34" , "23" , FALSE                  ,
            "cat_2"       , "43" , "15" , FALSE                  ,
            "  sub_cat_2" , "12" , "73" , FALSE
        ),
        tibble::tribble(
            ~my_label       , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_2"         , "43" , "15" , FALSE                  ,
            "  sub_cat_2"   , "12" , "73" , FALSE                  ,
            "    sub_cat_3" , "76" , "10" , FALSE
        ),
        tibble::tribble(
            ~my_label      , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"        , "56" , "65" , FALSE                  ,
            "  sub_cat_3a" , "98" , "78" , FALSE
        ),
        tibble::tribble(
            ~my_label          , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"            , "56" , "65" , FALSE                  ,
            "  sub_cat_3b"     , NA   , NA   , TRUE                   ,
            "    sub_cat_3b_1" , "11" , "35" , FALSE
        ),
        tibble::tribble(
            ~my_label          , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"            , "56" , "65" , FALSE                  ,
            "  sub_cat_3b"     , NA   , NA   , TRUE                   ,
            "    sub_cat_3b_3" , " 5" , " 8" , FALSE
        )
        # nolint end
    )
    expect_equal(auto_split, man_split, ignore_attr = TRUE)

    # increase the max_rows
    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = page_plan(max_rows = 8)
    )
    auto_split <- apply_tfrmt(dat_summ, mytfrmt)

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label          , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_1"            , "34" , "23" , FALSE                  ,
            "cat_2"            , "43" , "15" , FALSE                  ,
            "  sub_cat_2"      , "12" , "73" , FALSE                  ,
            "    sub_cat_3"    , "76" , "10" , FALSE                  ,
            "cat_3"            , "56" , "65" , FALSE                  ,
            "  sub_cat_3a"     , "98" , "78" , FALSE                  ,
            "  sub_cat_3b"     , NA   , NA   , TRUE                   ,
            "    sub_cat_3b_1" , "11" , "35" , FALSE
        ),
        tibble::tribble(
            ~my_label          , ~trt , ~pla , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"            , "56" , "65" , FALSE                  ,
            "  sub_cat_3b"     , NA   , NA   , TRUE                   ,
            "    sub_cat_3b_3" , " 5" , " 8" , FALSE
        )
        # nolint end
    )
    expect_equal(auto_split, man_split, ignore_attr = TRUE)
})

test_that("page plan with both page_structure and max_rows", {
    # nolint start: commas_linter
    dat_summ <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      , ~prm  , ~column , ~val ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "trt"   ,   34 ,
        "cat_2" , "cat_2"      , "cat_2"        , "pct" , "trt"   ,   43 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "trt"   ,   12 ,
        "cat_2" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "trt"   ,   76 ,
        "cat_3" , "cat_3"      , "cat_3"        , "pct" , "trt"   ,   56 ,
        "cat_3" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "trt"   ,   98 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "trt"   ,   11 ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "trt"   ,    5
    )
    # nolint end

    mypp <- page_plan(
        page_structure(
            group_val = list(
                grp1 = ".default"
            )
        ),
        max_rows = 3
    )

    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = mypp
    )
    auto_split <- apply_tfrmt(dat_summ, mytfrmt)

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_1"   , "34" , FALSE
        ),
        tibble::tribble(
            ~my_label       , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_2"         , "43" , FALSE                  ,
            "  sub_cat_2"   , "12" , FALSE                  ,
            "    sub_cat_3" , "76" , FALSE
        ),
        tibble::tribble(
            ~my_label      , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"        , "56" , FALSE                  ,
            "  sub_cat_3a" , "98" , FALSE
        ),
        tibble::tribble(
            ~my_label          , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"            , "56" , FALSE                  ,
            "  sub_cat_3b"     , NA   , TRUE                   ,
            "    sub_cat_3b_1" , "11" , FALSE
        ),
        tibble::tribble(
            ~my_label          , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_3"            , "56" , FALSE                  ,
            "  sub_cat_3b"     , NA   , TRUE                   ,
            "    sub_cat_3b_3" , " 5" , FALSE
        )
        # nolint end
    )
    expect_equal(
        auto_split,
        man_split,
        ignore_attr = TRUE
    )

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c(
            "grp1: cat_1",
            "grp1: cat_2",
            "grp1: cat_3",
            "grp1: cat_3",
            "grp1: cat_3"
        )
    )
})

test_that("page plan with page_structure, single level variable", {
    # nolint start: commas_linter
    dat_summ <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      , ~prm  , ~column , ~val ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "trt"   ,   34 ,
        "cat_1" , "cat_2"      , "cat_2"        , "pct" , "trt"   ,   43 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "trt"   ,   12 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "trt"   ,   76 ,
        "cat_1" , "cat_3"      , "cat_3"        , "pct" , "trt"   ,   56 ,
        "cat_1" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "trt"   ,   98 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "trt"   ,   11 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "trt"   ,    5
    )
    # nolint end

    mypp <- page_plan(
        page_structure(
            group_val = list(
                grp1 = ".default"
            )
        )
    )

    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = mypp
    )
    auto_split <- apply_tfrmt(dat_summ, mytfrmt)

    man_split <- list(
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label          , ~trt , ~`..tfrmt_row_grp_lbl` ,
            "cat_1"            , "34" , FALSE                  ,
            "  cat_2"          , "43" , FALSE                  ,
            "  sub_cat_2"      , "12" , FALSE                  ,
            "    sub_cat_3"    , "76" , FALSE                  ,
            "  cat_3"          , "56" , FALSE                  ,
            "  sub_cat_3a"     , "98" , FALSE                  ,
            "  sub_cat_3b"     , NA   , TRUE                   ,
            "    sub_cat_3b_1" , "11" , FALSE                  ,
            "    sub_cat_3b_3" , " 5" , FALSE
        )
        # nolint end
    )

    expect_equal(auto_split, man_split, ignore_attr = TRUE)

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        "grp1: cat_1"
    )
})

test_that("page_plan() with transform", {
    # transform as formula
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      , ~prm  , ~column , ~val ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "trt"   ,   34 ,
        "cat_1" , "cat_2"      , "cat_2"        , "pct" , "trt"   ,   43 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "trt"   ,   12 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "trt"   ,   76 ,
        "cat_1" , "cat_3"      , "cat_3"        , "pct" , "trt"   ,   56 ,
        "cat_1" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "trt"   ,   98 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "trt"   ,   11 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "trt"   ,    5
    )
    # nolint end

    tfrmt_plan <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = page_plan(
            page_structure(
                group_val = list(
                    grp1 = ".default"
                )
            ),
            transform = ~ stringr::str_replace(
                .x,
                stringr::fixed("grp1"),
                "group 1"
            )
        )
    )

    auto_split <- apply_tfrmt(test_data, tfrmt_plan)

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        "group 1: cat_1"
    )

    # transform as function
    tfrmt_plan$page_plan$transform <- function(x) {
        x |>
            stringr::str_replace(stringr::fixed("grp1"), "group 1") |>
            stringr::str_replace(stringr::fixed("cat_"), "category ")
    }

    auto_split <- apply_tfrmt(test_data, tfrmt_plan)

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        "group 1: category 1"
    )
})

test_that("page_plan() with transform and multiple 'page by' variables", {
    # nolint start: commas_linter
    test_data <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      , ~prm  , ~column , ~val ,
        "cat_1" , "cat_1"      , "cat_1"        , "pct" , "trt"   ,   34 ,
        "cat_1" , "cat_2"      , "cat_2"        , "pct" , "trt"   ,   43 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_2"    , "pct" , "trt"   ,   12 ,
        "cat_1" , "sub_cat_2"  , "sub_cat_3"    , "pct" , "trt"   ,   76 ,
        "cat_1" , "cat_3"      , "cat_3"        , "pct" , "trt"   ,   56 ,
        "cat_1" , "sub_cat_3a" , "sub_cat_3a"   , "pct" , "trt"   ,   98 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_1" , "pct" , "trt"   ,   11 ,
        "cat_1" , "sub_cat_3b" , "sub_cat_3b_3" , "pct" , "trt"   ,    5
    )
    # nolint end

    tfrmt_plan <- tfrmt(
        group = c("grp1", "grp2"),
        label = "my_label",
        param = "prm",
        column = "column",
        value = "val",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        page_plan = page_plan(
            page_structure(
                group_val = ".default"
            ),
            transform = NULL
        )
    )

    # without page label transformation
    auto_split <- apply_tfrmt(test_data, tfrmt_plan)

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c(
            "grp1: cat_1, grp2: cat_1",
            "grp1: cat_1, grp2: cat_2",
            "grp1: cat_1, grp2: sub_cat_2",
            "grp1: cat_1, grp2: cat_3",
            "grp1: cat_1, grp2: sub_cat_3a",
            "grp1: cat_1, grp2: sub_cat_3b"
        )
    )

    # with page label transformation
    # we want to go from `grp1: cat_1,\ngrp2: cat_1` to `Group 1 (cat_1),\nGroup 2 (cat_1)`
    tfrmt_plan$page_plan$transform <- function(x) {
        interim <- x |>
            stringr::str_replace_all(stringr::fixed("grp"), "Group ") |>
            stringr::str_replace_all(stringr::fixed(": "), " (") |>
            stringr::str_replace_all(stringr::fixed(","), "),")

        output <- stringr::str_pad(
            interim,
            width = nchar(interim) + 1,
            side = "right",
            pad = ")"
        )

        output
    }

    auto_split <- apply_tfrmt(test_data, tfrmt_plan)

    expect_identical(
        purrr::map_chr(auto_split, attr, ".page_note"),
        c(
            "Group 1 (cat_1), Group 2 (cat_1)",
            "Group 1 (cat_1), Group 2 (cat_2)",
            "Group 1 (cat_1), Group 2 (sub_cat_2)",
            "Group 1 (cat_1), Group 2 (cat_3)",
            "Group 1 (cat_1), Group 2 (sub_cat_3a)",
            "Group 1 (cat_1), Group 2 (sub_cat_3b)"
        )
    )
})

test_that("apply_page_plan() with label transformation in a complex table", {
    # include only subjects marked as part of the safety population
    adsl <- pharmaverseadam::adsl |>
        dplyr::filter(SAFFL == "Y")

    # Load adverse event data
    adae <- pharmaverseadam::adae |>
        dplyr::filter(SAFFL == "Y", TRTEMFL == "Y")

    # limit printed rows
    adae <- adae |>
        dplyr::filter(AESOC %in% unique(AESOC)[1:3]) |>
        dplyr::group_by(AESOC) |>
        dplyr::filter(AEDECOD %in% unique(AEDECOD)[1:3]) |>
        dplyr::ungroup()

    # Create an ARD that stacks hierarchical data of adverse events
    # Grouping by treatment, severity, system organ class, and preferred term
    suppressMessages({
        ard_ae <- cards::ard_stack_hierarchical(
            data = adae,
            # by variables must be present in the denominator dataset
            by = c(TRT01A, AESEV),
            variables = c(AESOC, AETERM),
            denominator = adsl,
            statistic = ~ c("n", "p"),
            id = USUBJID,
            over_variables = TRUE,
            overall = TRUE
        )
    })

    # create an ARD for where AESEV is "TOTAL"
    ard_ae2 <- cards::ard_stack_hierarchical(
        data = adae,
        # Note: by variables must be present in the denominator dataset
        by = TRT01A,
        variables = c(AESOC, AETERM),
        denominator = adsl,
        statistic = ~ c("n", "p"),
        id = USUBJID,
        over_variables = TRUE,
        overall = TRUE
    )

    # Keep required AESEV "TOTAL" rows
    ard_ae2 <- ard_ae2 |>
        dplyr::filter(
            variable != "TRT01A",
            group1 != "AESOC",
            group1 != "AESEV"
        )

    ard_ae4 <- ard_ae |>
        # combine the ards and convert them to the format required for tfrmt
        cards::bind_ard(ard_ae2) |>
        # reshape the data
        shuffle_card(
            by = c("TRT01A", "AESEV"),
            fill_overall = "Total",
            fill_hierarchical_overall = "ANY EVENT"
        ) |>
        # transform group-level freqs/pcts into a singular "bigN" row
        prep_big_n(
            vars = "TRT01A"
        ) |>
        # for nested variables, fill any missing values with "ANY EVENT"
        prep_hierarchical_fill(
            vars = c("AESOC", "AETERM"),
            fill = "ANY EVENT"
        )

    # create ordering variables, sort by AESOC using the total AESEV variable
    ordering_aesoc <- ard_ae4 |>
        dplyr::filter(
            stat_name == "n",
            AETERM == "ANY EVENT",
            TRT01A == "Total",
            AESEV == "Total"
        ) |>
        dplyr::arrange(
            dplyr::desc(
                stat
            )
        ) |>
        dplyr::mutate(
            ord1 = dplyr::row_number()
        ) |>
        dplyr::select(
            AESOC,
            ord1
        )

    # Sort by AETERM after AESOC
    ordering_aeterm <- ard_ae4 |>
        dplyr::filter(
            TRT01A == "Total",
            stat_name == "n",
            AESEV == "Total"
        ) |>
        dplyr::group_by(
            AESOC
        ) |>
        dplyr::arrange(
            dplyr::desc(
                stat
            )
        ) |>
        dplyr::mutate(
            ord2 = dplyr::row_number()
        ) |>
        dplyr::select(
            AESOC,
            AETERM,
            ord2
        )

    # Join on ordering columns
    ard_ae5 <- ard_ae4 |>
        dplyr::full_join(
            ordering_aesoc,
            by = "AESOC"
        ) |>
        dplyr::full_join(
            ordering_aeterm,
            by = c("AESOC", "AETERM")
        )

    # Extract N values for each treatment where stat_name == "bigN" and use them
    # to put in names of treatment for formatting output
    treatment_N <- ard_ae5 |>
        dplyr::filter(
            stat_name == "bigN"
        ) |>
        dplyr::select(
            TRT01A,
            stat
        ) |>
        dplyr::rename(
            stat_N = stat
        )

    ard_ae6 <- ard_ae5 |>
        dplyr::filter(stat_name != "bigN") |>
        dplyr::left_join(treatment_N, by = "TRT01A", suffix = c("", "_N")) |>
        dplyr::rename(Treatment = TRT01A) |>
        dplyr::mutate(
            Treatment = dplyr::case_when(
                Treatment == "Xanomeline Low Dose" ~ paste0(
                    "Xanomeline Low Dose (N=",
                    stat_N,
                    ")"
                ),
                Treatment == "Xanomeline High Dose" ~ paste0(
                    "Xanomeline High Dose (N=",
                    stat_N,
                    ")"
                ),
                Treatment == "Placebo" ~ paste0("Placebo (N=", stat_N, ")"),
                TRUE ~ Treatment
            )
        ) |>
        # Remove extra stat column
        dplyr::select(
            -stat_N
        ) |>
        # remove total treatment column
        dplyr::filter(
            Treatment != "Total"
        ) |>
        dplyr::select(
            Treatment,
            AESOC,
            AETERM,
            stat,
            stat_name,
            AESEV,
            ord1,
            ord2
        )

    # test with transform as formula
    test_tfrmt <- tfrmt_n_pct(
        n = "n",
        pct = "p",
        pct_frmt_when = frmt_when(
            "==1" ~ frmt("(100%)"),
            ">=0.995" ~ frmt("(>99%)"),
            "==0" ~ frmt(""),
            "<=0.01" ~ frmt("(<1%)"),
            "TRUE" ~ frmt("(xx.x%)", transform = ~ . * 100)
        )
    ) |>
        tfrmt(
            group = c(Treatment, AESOC),
            label = AETERM,
            param = stat_name,
            value = stat,
            column = AESEV,
            sorting_cols = c(Treatment, ord1, ord2),
            col_plan = col_plan(
                "System Organ Class
                Preferred Term" = AESOC,
                -Treatment,
                -ord1,
                -ord2
            ),
            page_plan = page_plan(
                page_structure(
                    group_val = list(
                        Treatment = ".default"
                    )
                ),
                note_loc = "subtitle",
                transform = ~ stringr::str_replace(
                    .x,
                    stringr::fixed("Treatment"),
                    "Group"
                )
            ),
            row_grp_plan = row_grp_plan(
                row_grp_structure(
                    group_val = ".default",
                    element_block = element_block(post_space = " ")
                )
            )
        )

    auto_split <- apply_tfrmt(ard_ae6, test_tfrmt)

    expect_identical(
        purrr::map_chr(
            auto_split,
            attr,
            ".page_note"
        ),
        c(
            "Group: Placebo (N=86)",
            "Group: Xanomeline High Dose (N=72)",
            "Group: Xanomeline Low Dose (N=96)"
        )
    )

    # test with transform as function
    test_tfrmt$page_plan$transform <- function(x) {
        stringr::str_replace(x, stringr::fixed("Treatment"), "Group")
    }

    auto_split <- apply_tfrmt(ard_ae6, test_tfrmt)

    expect_identical(
        purrr::map_chr(
            auto_split,
            attr,
            ".page_note"
        ),
        c(
            "Group: Placebo (N=86)",
            "Group: Xanomeline High Dose (N=72)",
            "Group: Xanomeline Low Dose (N=96)"
        )
    )

    # test with transform NULL -> we get the original behaviour (page labels using
    # the variable name - Treatment)
    test_tfrmt$page_plan$transform <- NULL

    auto_split <- apply_tfrmt(ard_ae6, test_tfrmt)

    expect_identical(
        purrr::map_chr(
            auto_split,
            attr,
            ".page_note"
        ),
        c(
            "Treatment: Placebo (N=86)",
            "Treatment: Xanomeline High Dose (N=72)",
            "Treatment: Xanomeline Low Dose (N=96)"
        )
    )
})

test_that("page_plan handles empty string groups without Index 1 error", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp , ~lbl   , ~prm , ~trt ,
        ""   , "summ" , "n"  ,   22 ,
        "A"  , "a"    , "n"  ,   22 ,
        "A"  , "b"    , "n"  ,   11 ,
        "B"  , "a"    , "n"  ,   24 ,
        "B"  , "b"    , "n"  ,   55
    ) %>%
        # nolint end
        tidyr::pivot_longer(
            trt,
            names_to = "column",
            values_to = "value"
        )

    mytfrmt <- tfrmt(
        group = "grp",
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(post_space = " ")
            )
        ),
        page_plan = page_plan(max_rows = 4)
    )

    # confirm "Unable to apply apply_page_plan" message doesnt appears
    expect_no_error({
        expect_no_warning({
            expect_silent({
                result <- print_to_gt(mytfrmt, df)
            })
        })
    })

    expect_s3_class(result, "gt_group")
})

test_that("page_plan handles empty string groups in factor columns, with no row group plan", {
    # Create data where 'grp' is explicitly a factor
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp , ~lbl   , ~prm , ~trt ,
        ""   , "summ" , "n"  ,   22 ,
        "A"  , "a"    , "n"  ,   22 ,
        "A"  , "b"    , "n"  ,   11 ,
        "B"  , "a"    , "n"  ,   24 ,
        "B"  , "b"    , "n"  ,   55
    ) %>%
        # nolint end
        dplyr::mutate(
            grp = factor(grp, levels = c("A", "B", ""))
        ) %>% # Explicitly a factor
        tidyr::pivot_longer(
            trt,
            names_to = "column",
            values_to = "value"
        )

    mytfrmt <- tfrmt(
        group = "grp",
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        page_plan = page_plan(max_rows = 4)
    )

    expect_no_error({
        result <- print_to_gt(mytfrmt, df)
    })

    expect_s3_class(result, "gt_group")
})

test_that("Page plan with max_rows edge cases: spanning and too-small max_rows", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~trt ,
        "AA"  , "A"   , "a"  , "n"  ,   22 ,
        "AA"  , "A"   , "b"  , "n"  ,   11 ,
        "AA"  , "B"   , "a"  , "n"  ,   24 ,
        "BB"  , "B"   , "b"  , "n"  ,   55 ,
        "BB"  , "C"   , "a"  , "n"  ,   12 ,
        "BB"  , "C"   , "b"  , "n"  ,   19 ,
    ) %>%
        # nolint end
        tidyr::pivot_longer(
            trt,
            names_to = "column",
            values_to = "value"
        )
    mytfrmt <- tfrmt(
        group = c("grp1", "grp2"),
        label = "lbl",
        param = "prm",
        column = "column",
        value = "value",
        body_plan = body_plan(
            frmt_structure(
                frmt("xx")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(
                location = "spanning"
            )
        ),
        page_plan = page_plan(max_rows = 4)
    )
    # Spanning label_loc with adequate max_rows splits correctly
    expect_snapshot({
        result <- apply_tfrmt(df, mytfrmt)
        result
    })
    # max_rows too small for group labels triggers early return with message
    mytfrmt$row_grp_plan <- NULL
    mytfrmt$page_plan <- page_plan(max_rows = 2)
    expect_snapshot({
        result <- apply_tfrmt(df, mytfrmt)
        result
    })
})

test_that("apply_page_plan() max_rows counts indented groups for mixed location", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~ord , ~trt , ~param , ~value ,
        "A"   , "a"   , "a_1" , 1    , "x"  , "n"    , 1      ,
        "A"   , "a"   , "a_2" , 2    , "x"  , "n"    , 2      ,
        "A"   , "b"   , "b_1" , 3    , "x"  , "n"    , 3
    )
    # nolint end

    spec <- tfrmt(
        group = c(grp1, grp2),
        label = lbl,
        column = trt,
        param = param,
        value = value,
        sorting_cols = ord,
        col_plan = col_plan(-ord),
        body_plan = body_plan(
            frmt_structure(frmt("x"))
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc("mixed", column_grps = "grp1")
        ),
        page_plan = page_plan(max_rows = 3)
    )
    out <- apply_tfrmt(df, spec, mock = FALSE)

    # each page holds max_rows rows including the inserted grp2 header rows
    expect_length(out, 2)
    expect_identical(out[[1]]$lbl, c("a", "  a_1", "  a_2"))
    expect_identical(out[[2]]$lbl, c("b", "  b_1"))
    expect_identical(names(out[[1]]), c("grp1", "lbl", "x", "..tfrmt_row_grp_lbl"))
})

test_that("apply_page_plan() page_structure splits by column group for mixed location", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~grp3 , ~lbl , ~ord , ~trt , ~param , ~value ,
        "A"   , "a"   , "i"   , "l1" , 1    , "x"  , "n"    , 1      ,
        "A"   , "b"   , "k"   , "l3" , 2    , "x"  , "n"    , 2      ,
        "B"   , "c"   , "m"   , "l4" , 3    , "x"  , "n"    , 3
    )
    # nolint end

    spec <- tfrmt(
        group = c(grp1, grp2, grp3),
        label = lbl,
        column = trt,
        param = param,
        value = value,
        sorting_cols = ord,
        col_plan = col_plan(-ord),
        body_plan = body_plan(
            frmt_structure(frmt("x"))
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc("mixed", column_grps = "grp1")
        ),
        page_plan = page_plan(
            page_structure(group_val = list(grp1 = ".default"))
        )
    )
    out <- apply_tfrmt(df, spec, mock = FALSE)

    expect_length(out, 2)
    expect_identical(
        out[[1]]$lbl,
        c("a", "  i", "    l1", "b", "  k", "    l3")
    )
    expect_identical(out[[2]]$lbl, c("c", "  m", "    l4"))
    expect_identical(
        names(out[[2]]),
        c("grp1", "lbl", "x", "..tfrmt_row_grp_lbl")
    )
})
