test_that("insert post space - single grouping variable", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        label = as.character(1:4),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(
            location = "spanning"
        )
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1),
            rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , " "    , " "        , " "        , " "        ,
            "B"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , " "    , " "        , " "        , " "        ,
            "C"   , "3"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , " "    , " "        , " "        , " "        ,
            "D"   , "4"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "D"   , " "    , " "        , " "        , " "        ,
        )
        # nolint end
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = " ")
        )
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1),
            rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , " "    , " "        , " "        , " "        ,
            "B"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , " "    , " "        , " "        , " "        ,
            "C"   , "3"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , " "    , " "        , " "        , " "        ,
            "D"   , "4"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "D"   , " "    , " "        , " "        , " "        ,
        )
        # nolint end
    )
})

test_that("insert post space - two grouping variables", {
    df <- tibble::tibble(
        tidyr::crossing(
            grp1 = c("A", "B", "C"),
            grp2 = c("a", "b"),
            label = as.character(1:2)
        ),
        trtA = rep("xx (xx%)", 12),
        trtB = rep("xx (xx%)", 12),
        trtC = rep("xx (xx%)", 12)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = list(
                grp1 = ".default",
                grp2 = "b"
            ),
            element_block = element_block(
                post_space = " "
            )
        ),
        label_loc = element_row_grp_loc(
            location = "spanning"
        )
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1, grp2),
            label = rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , " "    , " "        , " "        , " "        ,
            "B"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , " "    , " "        , " "        , " "        ,
            "C"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , " "    , " "        , " "        , " "        ,
        )
        # nolint end
    )

    # grouping var not referenced - assumed NULL
    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = list(grp1 = "A"),
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(
            location = "spanning"
        )
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1, grp2),
            label = rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , " "    , " "        , " "        , " "        ,
            "B"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "a"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , "2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)"
        )
        # nolint end
    )
})


test_that("insert mix - single grouping variable", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = c("A", "C"),
            element_block = element_block(post_space = "---")
        ),
        row_grp_structure(
            group_val = "B",
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(
            location = "spanning"
        )
    )

    expect_identical(
        apply_row_grp_struct(df, sample_grp_plan$struct_list, vars(grp1)) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "--------" , "--------" , "--------" ,
            "B"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , " "        , " "        , " "        ,
            "C"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "--------" , "--------" , "--------" ,
            "D"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)"
        )
        # nolint end
    )
})


test_that("insert post space after specific value", {
    df <- tibble::tibble(
        tidyr::crossing(
            grp1 = c("A", "B", "C"),
            grp2 = c("a", "b")
        ),
        label = "1",
        trtA = rep("xx (xx%)", 6),
        trtB = rep("xx (xx%)", 6),
        trtC = rep("xx (xx%)", 6)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = list(grp1 = "A", grp2 = "b"),
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1, grp2),
            label = rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , " "    , " "        , " "        , " "        ,
            "B"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)"
        )
        # nolint end
    )
})


test_that("overlapping row_grp_structures - prefers latest", {
    df <- tibble::tibble(
        tidyr::crossing(
            grp1 = c("A", "B", "C"),
            grp2 = c("a", "b")
        ),
        label = "1",
        trtA = rep("xx (xx%)", 6),
        trtB = rep("xx (xx%)", 6),
        trtC = rep("xx (xx%)", 6)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = " ")
        ),
        row_grp_structure(
            group_val = list(grp1 = "A", grp2 = "b"),
            element_block = element_block(post_space = "***")
        ),
        label_loc = element_row_grp_loc(
            location = "column"
        )
    )

    expect_identical(
        apply_row_grp_struct(
            df,
            sample_grp_plan$struct_list,
            vars(grp1, grp2),
            label = rlang::sym("label")
        ) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~grp2 , ~label , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "a"   , " "    , " "        , " "        , " "        ,
            "A"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "b"   , "*"    , "********" , "********" , "********" ,
            "B"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "a"   , " "    , " "        , " "        , " "        ,
            "B"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "b"   , " "    , " "        , " "        , " "        ,
            "C"   , "a"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "a"   , " "    , " "        , " "        , " "        ,
            "C"   , "b"   , "1"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "b"   , " "    , " "        , " "        , " "
        )
        # nolint end
    )
})


test_that("no post space added if NULL", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = NULL)
        ),
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_struct(df, sample_grp_plan$struct_list, vars(grp1)),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "D"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        )
        # nolint end
    )
})


test_that("post space is truncated to data width", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = "----------------------")
        ),
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_struct(df, sample_grp_plan$struct_list, vars(grp1)) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "--------" , "--------" , "--------" ,
            "B"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "--------" , "--------" , "--------" ,
            "C"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "--------" , "--------" , "--------" ,
            "D"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "D"   , "--------" , "--------" , "--------"
        )
        # nolint end
    )
})


test_that("do not recycle the post space for full width", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = "--", fill = FALSE)
        ),
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_struct(df, sample_grp_plan$struct_list, vars(grp1)) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~trtA      , ~trtB      , ~trtC      ,
            "A"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "A"   , "--"       , "--"       , "--"       ,
            "B"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "B"   , "--"       , "--"       , "--"       ,
            "C"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "C"   , "--"       , "--"       , "--"       ,
            "D"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "D"   , "--"       , "--"       , "--"
        )
        # nolint end
    )
})

test_that("post space works when data contains NAs", {
    df <- tibble::tibble(
        grp1 = c("A", "B", "C", "D"),
        trtA = rep("xx (xx%)", 4),
        trtB = rep("xx (xx%)", 4),
        trtC = rep("xx (xx%)", 4),
        other = c("a", "a", "b", NA)
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = "----------------------")
        ),
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_struct(df, sample_grp_plan$struct_list, vars(grp1)) %>%
            dplyr::select(-..tfrmt_post_space_row),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1 , ~trtA      , ~trtB      , ~trtC      , ~other ,
            "A"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , "a"    ,
            "A"   , "--------" , "--------" , "--------" , "-"    ,
            "B"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , "a"    ,
            "B"   , "--------" , "--------" , "--------" , "-"    ,
            "C"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , "b"    ,
            "C"   , "--------" , "--------" , "--------" , "-"    ,
            "D"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , NA     ,
            "D"   , "--------" , "--------" , "--------" , "-"
        )
        # nolint end
    )
})

test_that("Check combine_group_cols with a single group", {
    mock_single_grp <- tibble::tibble(
        tidyr::crossing(
            grp1 = c("A", "B", "C"),
            lab = c("a", "b")
        ),
        trtA = rep("xx (xx%)", 6),
        trtB = rep("xx (xx%)", 6),
        trtC = rep("xx (xx%)", 6)
    )

    auto_test_no_span <- combine_group_cols(
        mock_single_grp,
        group = vars(grp1),
        label = rlang::sym("lab")
    )
    # nolint start: commas_linter
    man_test_no_span <- tibble::tribble(
        ~grp1 , ~lab  , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
        "A"   , "A"   , NA         , NA         , NA         , TRUE                 ,
        "A"   , "  a" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "A"   , "  b" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "B"   , "B"   , NA         , NA         , NA         , TRUE                 ,
        "B"   , "  a" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "B"   , "  b" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "C"   , "C"   , NA         , NA         , NA         , TRUE                 ,
        "C"   , "  a" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "C"   , "  b" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
    )
    # nolint end

    expect_identical(auto_test_no_span, man_test_no_span)
    #With spanning (so no change to the data)
    expect_identical(
        combine_group_cols(
            mock_single_grp,
            group = vars(grp1),
            label = rlang::sym("lab"),
            element_row_grp_loc(
                location = "spanning"
            )
        ) %>%
            dplyr::select(-..tfrmt_row_grp_lbl),
        mock_single_grp
    )
})


test_that("Check combine_group_cols with a multi groups", {
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1    , ~grp2    , ~my_label    ,
        "grp1_1" , "grp2_1" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "my_label_2" ,
        "grp1_2" , "grp2_1" , "my_label_1" ,
        "grp1_2" , "grp2_1" , "my_label_2" ,
        "grp1_2" , "grp2_2" , "my_label_1" ,
        "grp1_2" , "grp2_2" , "my_label_2" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8),
            trtB = rep("xx (xx%)", 8),
            trtC = rep("xx (xx%)", 8)
        )

    auto_test_no_span <- combine_group_cols(
        mock_multi_grp,
        group = vars(grp1, grp2),
        label = rlang::sym("my_label"),
        element_row_grp_loc(location = "indented")
    )

    # nolint start: commas_linter
    man_test_no_span <- tibble::tribble(
        ~grp1    , ~my_label        , ~grp2    , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
        "grp1_1" , "grp1_1"         , NA       , NA         , NA         , NA         , TRUE                 ,
        "grp1_1" , "  grp2_1"       , "grp2_1" , NA         , NA         , NA         , TRUE                 ,
        "grp1_1" , "    my_label_1" , "grp2_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_1" , "    my_label_2" , "grp2_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_1" , "  grp2_2"       , "grp2_2" , NA         , NA         , NA         , TRUE                 ,
        "grp1_1" , "    my_label_1" , "grp2_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_1" , "    my_label_2" , "grp2_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_2" , "grp1_2"         , NA       , NA         , NA         , NA         , TRUE                 ,
        "grp1_2" , "  grp2_1"       , "grp2_1" , NA         , NA         , NA         , TRUE                 ,
        "grp1_2" , "    my_label_1" , "grp2_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_2" , "    my_label_2" , "grp2_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_2" , "  grp2_2"       , "grp2_2" , NA         , NA         , NA         , TRUE                 ,
        "grp1_2" , "    my_label_1" , "grp2_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_2" , "    my_label_2" , "grp2_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
    )
    # nolint end

    expect_identical(auto_test_no_span, man_test_no_span)

    auto_test_with_span <- combine_group_cols(
        mock_multi_grp,
        group = vars(grp1, grp2),
        label = rlang::sym("my_label"),
        element_row_grp_loc(
            location = "spanning"
        )
    )

    #Should be the same as removing a group
    man_test_with_span <- mock_multi_grp %>%
        dplyr::group_by(grp1) %>%
        dplyr::group_split() %>%
        purrr::map_dfr(
            combine_group_cols,
            group = vars(grp2),
            label = rlang::sym("my_label")
        ) %>%
        dplyr::select(
            grp1,
            grp2,
            everything()
        ) %>%
        dplyr::mutate(
            grp1 = ifelse(nzchar(grp1), grp1, NA)
        ) %>%
        tidyr::fill(grp1, .direction = "up")

    expect_identical(
        auto_test_with_span,
        man_test_with_span
    )
})


test_that("Check apply_row_grp_* w/ list-columns (in case of incomplete body_plan)", {
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1    , ~grp2    , ~my_label    ,
        "grp1_1" , "grp2_1" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "my_label_2" ,
        "grp1_2" , "grp2_1" , "my_label_1" ,
        "grp1_2" , "grp2_1" , "my_label_2" ,
        "grp1_2" , "grp2_2" , "my_label_1" ,
        "grp1_2" , "grp2_2" , "my_label_2" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8) %>% as.list(),
            trtB = rep("xx (xx%)", 8) %>% as.list(),
            trtC = rep("xx (xx%)", 8) %>% as.list()
        )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(
            location = "indented"
        )
    )

    auto_test_listcols <- apply_row_grp_lbl(
        mock_multi_grp,
        sample_grp_plan$label_loc,
        group = vars(grp1, grp2),
        label = rlang::sym("my_label")
    ) %>%
        remove_grp_cols(
            sample_grp_plan$label_loc,
            group = vars(grp1, grp2),
            label = rlang::sym("my_label")
        )

    # nolint start: commas_linter
    man_test_listcols <- tibble::tribble(
        ~my_label        , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
        "grp1_1"         , NA         , NA         , NA         , TRUE                 ,
        "  grp2_1"       , NA         , NA         , NA         , TRUE                 ,
        "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "  grp2_2"       , NA         , NA         , NA         , TRUE                 ,
        "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "grp1_2"         , NA         , NA         , NA         , TRUE                 ,
        "  grp2_1"       , NA         , NA         , NA         , TRUE                 ,
        "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "  grp2_2"       , NA         , NA         , NA         , TRUE                 ,
        "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
        "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
    ) %>%
        # nolint end
        dplyr::mutate(
            dplyr::across(trtA:trtC, ~ as.list(.x))
        )

    expect_identical(
        auto_test_listcols,
        man_test_listcols
    )

    auto_test_listcols <- apply_row_grp_struct(
        mock_multi_grp,
        sample_grp_plan$struct_list,
        group = vars(grp1, grp2),
        label = rlang::sym("my_label")
    ) %>%
        dplyr::select(-..tfrmt_post_space_row)

    # nolint start: commas_linter
    man_test_listcols <- tibble::tribble(
        ~grp1    , ~grp2    , ~my_label    , ~trtA      , ~trtB      , ~trtC      ,
        "grp1_1" , "grp2_1" , "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_1" , "grp2_1" , "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_1" , "grp2_1" , " "          , " "        , " "        , " "        ,
        "grp1_1" , "grp2_2" , "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_1" , "grp2_2" , "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_1" , "grp2_2" , " "          , " "        , " "        , " "        ,
        "grp1_2" , "grp2_1" , "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_2" , "grp2_1" , "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_2" , "grp2_1" , " "          , " "        , " "        , " "        ,
        "grp1_2" , "grp2_2" , "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_2" , "grp2_2" , "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "grp1_2" , "grp2_2" , " "          , " "        , " "        , " "
    ) %>%
        # nolint end
        dplyr::mutate(
            dplyr::across(
                trtA:trtC,
                ~ as.list(.x)
            )
        )

    expect_identical(auto_test_listcols, man_test_listcols)
})


test_that("> 2 groups with and without spanner_label", {
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1    , ~grp2    , ~grp3    , ~my_label    ,
        "grp1_1" , "grp2_1" , "grp3_1" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "grp3_1" , "my_label_2" ,
        "grp1_1" , "grp2_1" , "grp3_2" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "grp3_2" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "grp3_1" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "grp3_1" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "grp3_2" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "grp3_2" , "my_label_2" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8),
            trtB = rep("xx (xx%)", 8),
            trtC = rep("xx (xx%)", 8)
        )

    plan_no_span <- row_grp_plan()

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            plan_no_span$label_loc,
            vars(grp1, grp2, grp3),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(
                plan_no_span$label_loc,
                vars(grp1, grp2, grp3)
            ),
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label          , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
            "grp1_1"           , NA         , NA         , NA         , TRUE                 ,
            "  grp2_1"         , NA         , NA         , NA         , TRUE                 ,
            "    grp3_1"       , NA         , NA         , NA         , TRUE                 ,
            "      my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "      my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "    grp3_2"       , NA         , NA         , NA         , TRUE                 ,
            "      my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "      my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "  grp2_2"         , NA         , NA         , NA         , TRUE                 ,
            "    grp3_1"       , NA         , NA         , NA         , TRUE                 ,
            "      my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "      my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "    grp3_2"       , NA         , NA         , NA         , TRUE                 ,
            "      my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "      my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
        )
        # nolint end
    )

    plan_with_span <- row_grp_plan(
        label_loc = element_row_grp_loc(
            location = "spanning"
        )
    )

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            plan_with_span$label_loc,
            vars(grp1, grp2, grp3),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(plan_with_span$label_loc, vars(grp1, grp2, grp3)),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1    , ~my_label        , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
            "grp1_1" , "grp2_1"         , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "  grp3_1"       , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "  grp3_2"       , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "grp2_2"         , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "  grp3_1"       , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "  grp3_2"       , NA         , NA         , NA         , TRUE                 ,
            "grp1_1" , "    my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "grp1_1" , "    my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
        ) %>%
            # nolint end
            dplyr::group_by(grp1)
    )
})


test_that("Summary rows are not indented", {
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1   , ~grp2        , ~my_label      ,
        "cat_1" , "cat_1"      , "cat_1"        ,
        "cat_2" , "cat_2"      , "cat_2"        ,
        "cat_2" , "sub_cat_2"  , "sub_cat_2"    ,
        "cat_2" , "sub_cat_2"  , "sub_cat_3"    ,
        "cat_3" , "cat_3"      , "cat_3"        ,
        "cat_3" , "sub_cat_3a" , "sub_cat_3a"   ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_1" ,
        "cat_3" , "sub_cat_3b" , "sub_cat_3b_3" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8),
            trtB = rep("xx (xx%)", 8),
            trtC = rep("xx (xx%)", 8)
        )

    plan_no_span <- row_grp_plan()

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            plan_no_span$label_loc,
            vars(grp1, grp2),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(
                plan_no_span$label_loc,
                vars(grp1, grp2)
            ),
        # nolint start: commas_linter
        tibble::tribble(
            ~my_label          , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
            "cat_1"            , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_2"            , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "  sub_cat_2"      , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "    sub_cat_3"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_3"            , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "  sub_cat_3a"     , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "  sub_cat_3b"     , NA         , NA         , NA         , TRUE                 ,
            "    sub_cat_3b_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "    sub_cat_3b_3" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
        )
        # nolint end
    )

    plan_with_span <- row_grp_plan(
        label_loc = element_row_grp_loc(location = "spanning")
    )

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            plan_with_span$label_loc,
            vars(grp1, grp2),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(
                plan_with_span$label_loc,
                vars(grp1, grp2)
            ),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1   , ~my_label        , ~trtA      , ~trtB      , ~trtC      , ~..tfrmt_row_grp_lbl ,
            "cat_1" , "cat_1"          , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_2" , "cat_2"          , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_2" , "sub_cat_2"      , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_2" , "  sub_cat_3"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_3" , "cat_3"          , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_3" , "sub_cat_3a"     , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_3" , "sub_cat_3b"     , NA         , NA         , NA         , TRUE                 ,
            "cat_3" , "  sub_cat_3b_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE                ,
            "cat_3" , "  sub_cat_3b_3" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" , FALSE
        ) %>%
            # nolint end
            dplyr::group_by(grp1)
    )

    plan_with_column <- row_grp_plan(
        label_loc = element_row_grp_loc(
            location = "column"
        )
    )

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            plan_with_column$label_loc,
            vars(grp1, grp2),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(
                plan_with_column$label_loc,
                vars(grp1, grp2)
            ),
        # nolint start: commas_linter
        tibble::tribble(
            ~grp1   , ~grp2        , ~my_label      , ~trtA      , ~trtB      , ~trtC      ,
            "cat_1" , "cat_1"      , "cat_1"        , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_2" , "cat_2"      , "cat_2"        , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_2" , "sub_cat_2"  , "sub_cat_2"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_2" , "sub_cat_2"  , "sub_cat_3"    , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_3" , "cat_3"      , "cat_3"        , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_3" , "sub_cat_3a" , "sub_cat_3a"   , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_3" , "sub_cat_3b" , "sub_cat_3b_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
            "cat_3" , "sub_cat_3b" , "sub_cat_3b_3" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        )
        # nolint end
    )
})

test_that("row order is retained for all selections", {
    # nolint start: commas_linter
    dat <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~prm , ~column , ~val , ~ord ,
        "d"   , "c"   , "n"  , "n"  ,       1 ,    1 ,    1 ,
        "a"   , "b"   , "m"  , "n"  ,       1 ,    2 ,    2 ,
        "q"   , "v"   , "s"  , "n"  ,       1 ,    3 ,    3 ,
        "b"   , "p"   , "e"  , "n"  ,       1 ,    4 ,    4
    )
    # nolint end

    tfrmt_temp <- tfrmt(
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
        )
    )

    gt_indented <- tfrmt_temp %>%
        tfrmt(
            row_grp_plan = row_grp_plan(
                label_loc = element_row_grp_loc(
                    location = "indented"
                )
            )
        ) %>%
        print_to_gt(dat)

    gt_indented_dat <- gt_indented$`_data`
    # nolint start: commas_linter
    gt_indented_man <- tibble::tribble(
        ~lbl    , ~`1` , ~..tfrmt_row_grp_lbl ,
        "d"     , NA   , TRUE                 ,
        "  c"   , NA   , TRUE                 ,
        "    n" , "1"  , FALSE                ,
        "a"     , NA   , TRUE                 ,
        "  b"   , NA   , TRUE                 ,
        "    m" , "2"  , FALSE                ,
        "q"     , NA   , TRUE                 ,
        "  v"   , NA   , TRUE                 ,
        "    s" , "3"  , FALSE                ,
        "b"     , NA   , TRUE                 ,
        "  p"   , NA   , TRUE                 ,
        "    e" , "4"  , FALSE
    )
    # nolint end

    expect_equal(
        gt_indented_dat,
        gt_indented_man,
        ignore_attr = c(".col_plan_vars", ".footnote_locs", ".stub_header")
    )

    gt_spanning <- tfrmt_temp %>%
        tfrmt(
            row_grp_plan = row_grp_plan(
                label_loc = element_row_grp_loc(
                    location = "spanning"
                )
            )
        ) %>%
        print_to_gt(dat)

    gt_spanning_dat <- gt_spanning$`_data`
    # nolint start: commas_linter
    gt_spanning_man <- tibble::tribble(
        ~grp1 , ~lbl  , ~`1` , ~..tfrmt_row_grp_lbl ,
        "d"   , "c"   , NA   , TRUE                 ,
        "d"   , "  n" , "1"  , FALSE                ,
        "a"   , "b"   , NA   , TRUE                 ,
        "a"   , "  m" , "2"  , FALSE                ,
        "q"   , "v"   , NA   , TRUE                 ,
        "q"   , "  s" , "3"  , FALSE                ,
        "b"   , "p"   , NA   , TRUE                 ,
        "b"   , "  e" , "4"  , FALSE
    )
    # nolint end
    expect_identical(gt_spanning_dat, gt_spanning_man)

    gt_column <- tfrmt_temp %>%
        tfrmt(
            row_grp_plan = row_grp_plan(
                label_loc = element_row_grp_loc(
                    location = "column"
                )
            )
        ) %>%
        print_to_gt(dat)

    gt_column_dat <- gt_column$`_data`
    # nolint start: commas_linter
    gt_column_man <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl , ~`1` , ~..tfrmt_row_grp_lbl ,
        "d"   , "c"   , "n"  , "1"  , FALSE                ,
        "a"   , "b"   , "m"  , "2"  , FALSE                ,
        "q"   , "v"   , "s"  , "3"  , FALSE                ,
        "b"   , "p"   , "e"  , "4"  , FALSE
    )
    # nolint end
    expect_equal(
        gt_column_dat,
        gt_column_man,
        ignore_attr = TRUE
    )

    # original order also respected if no order variable supplied
    tfrmt(
        group = c(grp1, grp2),
        label = lbl,
        column = column,
        value = val,
        param = prm,
        body_plan = body_plan(
            frmt_structure(
                frmt("x")
            )
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc(location = "indented")
        )
    ) %>%
        print_to_gt(
            dat |>
                dplyr::select(-ord)
        )

    gt_indented_dat <- gt_indented$`_data`
    # nolint start: commas_linter
    gt_indented_man <- tibble::tribble(
        ~lbl    , ~`1` , ~..tfrmt_row_grp_lbl ,
        "d"     , NA   , TRUE                 ,
        "  c"   , NA   , TRUE                 ,
        "    n" , "1"  , FALSE                ,
        "a"     , NA   , TRUE                 ,
        "  b"   , NA   , TRUE                 ,
        "    m" , "2"  , FALSE                ,
        "q"     , NA   , TRUE                 ,
        "  v"   , NA   , TRUE                 ,
        "    s" , "3"  , FALSE                ,
        "b"     , NA   , TRUE                 ,
        "  p"   , NA   , TRUE                 ,
        "    e" , "4"  , FALSE
    )
    # nolint end
    expect_equal(
        gt_indented_dat,
        gt_indented_man,
        ignore_attr = c(
            ".col_plan_vars",
            ".footnote_locs",
            ".stub_header"
        )
    )
})


test_that("Row group plans with col style plan", {
    # nolint start: commas_linter
    raw_dat <- tibble::tribble(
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
        sorting_cols = c(g1, g2),
        column = vars(column),
        value = value,
        param = param,
        body_plan = body_plan(
            frmt_structure(
                frmt("xx.xx")
            ),
            frmt_structure(
                frmt_combine(
                    "{n} ({pct}%)",
                    n = frmt("x"),
                    pct = frmt("xx.x")
                ),
                label_val = "n (%)"
            ),
            frmt_structure(
                frmt_combine(
                    "({q1}, {q3})",
                    q1 = frmt("xx"),
                    q3 = frmt("xx")
                ),
                label_val = "(q1, q3)"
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
            col_style_structure(align = "right", col = g1), # col must be the top lebel group
            col_style_structure(align = "right", col = one), # always bueno
            col_style_structure(
                align = "right",
                width = 4,
                col = vars(starts_with("trt"))
            ),
            col_style_structure(align = "left", col = trt1),
            col_style_structure(width = 10, col = four)
        )
    )

    ## suppressing warning from alignment using multiple values. Not pertinent to this test
    suppressWarnings({
        tfrmt_gt <- print_to_gt(plan, raw_dat)
    })

    expect_identical(
        tfrmt_gt$`_data` %>%
            dplyr::select(-`..tfrmt_row_grp_lbl`) %>%
            as.list(),
        # fmt: skip
        list(
            g1 = c(
                " G1", " G1", " G1", " G1", "G2_", "G2_", "G2_", "G2_", "G2_",
                " G3", " G3"
            ),
            one = c(
                "        g3", "     n (%)", "      mean", "  --------",
                "        g3", "      mean", "        sd", "    median",
                "  --------", "        g3", "  (q1, q3)"
            ),
            trt1 = c(
                NA, "12 (34.0%)", "          ", "----------", NA, "12.30     ",
                " 4.34     ", "14.00     ", "----------", NA, "(10, 20)  "
            ),
            trt2 = c(
                NA, "24\n(58.0%)", "          ", "----------", NA, "     15.40",
                "      8.25", "     16.00", "----------", NA, "  (22,\n  22)"
            ),
            four = c(NA, "", "<.001", "-----", NA, "", "", "", "-----", NA, "")
        )
    )

    # nolint start: commas_linter
    raw_dat <- tibble::tribble(
        ~g1   , ~g2       , ~one    , ~param , ~column , ~value ,
        "G1"  , "g3_long" , "n (%)" , "n"    , "trt1"  , 12     ,
        "G1"  , "g3"      , "n (%)" , "pct"  , "trt1"  , 34     ,
        "G2_" , "g3_long" , "mean"  , "mean" , "trt1"  , 12.3   ,
        "G2_" , "g3"      , "sd"    , "sd"   , "trt1"  ,  4.34  ,
        "G1"  , "g_long"  , "n (%)" , "n"    , "trt2"  , 24     ,
        "G1"  , "g3"      , "n (%)" , "pct"  , "trt2"  , 58     ,
        "G2_" , "g3_long" , "mean"  , "mean" , "trt2"  , 15.4   ,
        "G2_" , "g3"      , "sd"    , "sd"   , "trt2"  ,  8.25
    )
    # nolint end
    plan <- tfrmt(
        label = one,
        group = c(g1, g2),
        column = vars(column),
        value = value,
        param = param,
        body_plan = body_plan(
            frmt_structure(
                frmt("xx.xx")
            ),
            frmt_structure(
                frmt_combine(
                    "{n} ({pct}%)",
                    n = frmt("x"),
                    pct = frmt("xx.x")
                ),
                label_val = "n (%)"
            ),
            frmt_structure(
                frmt_combine(
                    "({q1}, {q3})",
                    q1 = frmt("xx"),
                    q3 = frmt("xx")
                ),
                label_val = "(q1, q3)"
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
                group_val = list(g1 = c("G1", "G2_"), g2 = ".default"),
                element_block = element_block(post_space = "----")
            ),
            label_loc = element_row_grp_loc(location = "column")
        ),
        col_style_plan = col_style_plan(
            col_style_structure(align = "right", col = g1), # col must be the top label group
            col_style_structure(align = "right", col = g2), # col must be the top label group
            col_style_structure(align = "right", col = one), # always bueno
            col_style_structure(
                align = "right",
                width = 4,
                col = vars(starts_with("trt"))
            ),
            col_style_structure(align = "left", col = trt1)
        )
    )
    tfrmt_gt <- print_to_gt(plan, raw_dat)

    expect_equal(
        tfrmt_gt$`_data` %>%
            dplyr::select(-`..tfrmt_row_grp_lbl`) %>%
            as.list(),
        # fmt: skip
        list(
            g1 = c(
                " G1", " G1", " G1", " G1", "G2_", "G2_", "G2_", "G2_", " G1"
            ),
            g2 = c(
                "g3_long", "g3_long", "     g3", "     g3", "g3_long",
                "g3_long", "     g3", "     g3", " g_long"
            ),
            one = c(
                "n (%)", "-----", "n (%)", "-----", " mean", "-----", "   sd",
                "-----", "n (%)"
            ),
            trt1 = c(
                "12.00", "-----", "34.00", "-----", "12.30", "-----", " 4.34",
                "-----", "     "
            ),
            trt2 = c(
                "     ", "-----", "58.00", "-----", "15.40", "-----", " 8.25",
                "-----", "24.00"
            )
        ),
        ignore_attr = TRUE
    )
})


test_that("Suppress printing of groups", {
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1    , ~grp2    , ~my_label    ,
        "grp1_1" , "grp2_1" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "my_label_2" ,
        "grp1_2" , "grp2_1" , "my_label_1" ,
        "grp1_2" , "grp2_1" , "my_label_2" ,
        "grp1_2" , "grp2_2" , "my_label_1" ,
        "grp1_2" , "grp2_2" , "my_label_2" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8),
            trtB = rep("xx (xx%)", 8),
            trtC = rep("xx (xx%)", 8)
        )

    my_plan <- row_grp_plan(
        label_loc = element_row_grp_loc(location = "noprint")
    )

    # nolint start: commas_linter
    df_no_grp <- tibble::tribble(
        ~my_label    , ~trtA      , ~trtB      , ~trtC      ,
        "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_1" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
        "my_label_2" , "xx (xx%)" , "xx (xx%)" , "xx (xx%)" ,
    )
    # nolint end

    expect_identical(
        apply_row_grp_lbl(
            mock_multi_grp,
            my_plan$label_loc,
            vars(grp1, grp2),
            rlang::sym("my_label")
        ) %>%
            remove_grp_cols(my_plan$label_loc, vars(grp1, grp2)),
        df_no_grp
    )
})


test_that("Row group plan indenting handles factor variables", {
    # nolint start: commas_linter
    dat <- tibble::tribble(
        ~grp_span , ~grp      , ~rowlbl     , ~column , ~param , ~value ,
        "span"    , "topgrp1" , "topgrp1"   , "A"     , "mean" ,      1 ,
        "span"    , "topgrp1" , "topgrp1"   , "B"     , "mean" ,      1 ,
        "span"    , "topgrp1" , "lowergrp1" , "A"     , "mean" ,      1 ,
        "span"    , "topgrp1" , "lowergrp1" , "B"     , "mean" ,      2 ,
        "span"    , "topgrp2" , "topgrp2"   , "A"     , "mean" ,      3 ,
        "span"    , "topgrp2" , "topgrp2"   , "B"     , "mean" ,      4 ,
        "span"    , "topgrp2" , "lowergrp1" , "A"     , "mean" ,      2 ,
        "span"    , "topgrp2" , "lowergrp1" , "B"     , "mean" ,      1 ,
    )
    # nolint end

    grp_plan <- row_grp_plan()

    # nolint start: commas_linter
    expected <- tibble::tribble(
        ~rowlbl         , ~column , ~param , ~value , ~..tfrmt_row_grp_lbl ,
        "span"          , NA      , NA     , NA     , TRUE                 ,
        "  topgrp1"     , "A"     , "mean" ,      1 , FALSE                ,
        "  topgrp1"     , "B"     , "mean" ,      1 , FALSE                ,
        "    lowergrp1" , "A"     , "mean" ,      1 , FALSE                ,
        "    lowergrp1" , "B"     , "mean" ,      2 , FALSE                ,
        "  topgrp2"     , "A"     , "mean" ,      3 , FALSE                ,
        "  topgrp2"     , "B"     , "mean" ,      4 , FALSE                ,
        "    lowergrp1" , "A"     , "mean" ,      2 , FALSE                ,
        "    lowergrp1" , "B"     , "mean" ,      1 , FALSE
    )
    # nolint end

    expect_identical(
        apply_row_grp_lbl(
            dat %>%
                dplyr::mutate(
                    dplyr::across(
                        grp_span:rowlbl,
                        as.factor
                    )
                ),
            grp_plan$label_loc,
            vars(grp_span, grp),
            rlang::sym("rowlbl")
        ) %>%
            remove_grp_cols(
                grp_plan$label_loc,
                vars(grp_span, grp)
            ),
        expected
    )

    expect_identical(
        apply_row_grp_lbl(
            dat %>%
                dplyr::mutate(
                    dplyr::across(
                        rowlbl,
                        as.factor
                    )
                ),
            grp_plan$label_loc,
            vars(grp_span, grp),
            rlang::sym("rowlbl")
        ) %>%
            remove_grp_cols(
                grp_plan$label_loc,
                vars(grp_span, grp)
            ),
        expected
    )

    expect_identical(
        apply_row_grp_lbl(
            dat %>%
                dplyr::mutate(
                    dplyr::across(
                        grp,
                        as.factor
                    )
                ),
            grp_plan$label_loc,
            vars(grp_span, grp),
            rlang::sym("rowlbl")
        ) %>%
            remove_grp_cols(
                grp_plan$label_loc,
                vars(grp_span, grp)
            ),
        expected
    )

    expect_identical(
        apply_row_grp_lbl(
            dat %>%
                dplyr::mutate(
                    dplyr::across(
                        grp_span,
                        as.factor
                    )
                ),
            grp_plan$label_loc,
            vars(grp_span, grp),
            rlang::sym("rowlbl")
        ) %>%
            remove_grp_cols(
                grp_plan$label_loc,
                vars(grp_span, grp)
            ),
        expected
    )
})


test_that("Check row group plan in tfrmt - expect error when NA in label column", {
    # create data
    data_ae2 <- data_ae %>%
        dplyr::group_by(AEBODSYS, AETERM) %>%
        dplyr::mutate(
            pct_high = value[col2 == "Xanomeline High Dose" & param == "pct"]
        ) %>%
        dplyr::ungroup() %>%
        dplyr::filter(pct_high > 10) %>%
        dplyr::select(-pct_high)

    data_ae2$AETERM <- ifelse(
        data_ae2$AETERM == "ANY BODY SYSTEM",
        NA,
        data_ae2$AETERM
    )

    # expect error message
    expect_message(
        {
            tfrmt(
                group = AEBODSYS,
                label = AETERM,
                column = c(col2, col1),
                param = param,
                value = value,
                sorting_cols = c(ord1, ord2),
                body_plan = body_plan(
                    frmt_structure(
                        frmt_combine(
                            "{n} {pct}",
                            n = frmt("XXX"),
                            pct = frmt_when(
                                "==100" ~ "",
                                "==0" ~ "",
                                TRUE ~ frmt("(xx.x %)")
                            )
                        )
                    ),
                    frmt_structure(
                        AEs = frmt("[XXX]")
                    ),
                    frmt_structure(
                        pval = frmt_when(
                            ">0.99" ~ ">0.99",
                            "<0.001" ~ "<0.001",
                            "<0.05" ~ frmt("x.xxx*"),
                            TRUE ~ frmt("x.xxx", missing = "--")
                        )
                    )
                ),
                col_plan = col_plan(
                    -starts_with("ord")
                )
            ) %>%
                print_to_gt(data_ae2) %>%
                gt::tab_options(
                    container.width = 1000
                )
        },
        paste(
            "Unable to to apply apply_row_grp_lbl.",
            "Reason: `label` column AETERM contains NA values. For group-level summary data, `label` and the relevant `group` values should match.",
            sep = "\n"
        )
    )
})


test_that("Check apply_row_grp_lbl - expect error when NA in label column", {
    # create mock data
    # nolint start: commas_linter
    mock_multi_grp <- tibble::tribble(
        ~grp1    , ~grp2    , ~my_label    ,
        "grp1_1" , "grp2_1" , "my_label_1" ,
        "grp1_1" , "grp2_1" , "my_label_2" ,
        "grp1_1" , "grp2_2" , "my_label_1" ,
        "grp1_1" , "grp2_2" , "my_label_2" ,
        "grp1_2" , "grp2_1" , "my_label_1" ,
        "grp1_2" , "grp2_1" , "my_label_2" ,
        "grp1_2" , "grp2_2" , "my_label_1" ,
        "grp1_2" , "grp2_2" , "my_label_2" ,
    ) %>%
        # nolint end
        dplyr::mutate(
            trtA = rep("xx (xx%)", 8),
            trtB = rep("xx (xx%)", 8),
            trtC = rep("xx (xx%)", 8)
        )

    mock_multi_grp$my_label <- ifelse(
        mock_multi_grp$my_label == "my_label_1",
        NA,
        mock_multi_grp$my_label
    )

    sample_grp_plan <- row_grp_plan(
        row_grp_structure(
            group_val = ".default",
            element_block = element_block(post_space = " ")
        ),
        label_loc = element_row_grp_loc(location = "indented")
    )

    # expect error message
    expect_error(
        {
            auto_test_listcols <- apply_row_grp_lbl(
                mock_multi_grp,
                sample_grp_plan$label_loc,
                group = vars(grp1, grp2),
                label = rlang::sym("my_label")
            )
        },
        paste(
            "`label` column my_label contains NA values. For group-level summary data, `label` and the relevant `group` values should match."
        )
    )
})

test_that("mixed location folds the non-column groups into the label column", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~ord , ~trt , ~param , ~value ,
        "A"   , "a"   , "a"   , 1    , "x"  , "n"    , 1      ,
        "A"   , "a"   , "a_1" , 2    , "x"  , "n"    , 2      ,
        "A"   , "b"   , "b_1" , 3    , "x"  , "n"    , 3      ,
        "B"   , "c"   , "c"   , 4    , "x"  , "n"    , 4      ,
        "B"   , "c"   , "c_1" , 5    , "x"  , "n"    , 5
    )
    # nolint end

    mk_tfrmt <- function(label_loc) {
        tfrmt(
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
            row_grp_plan = row_grp_plan(label_loc = label_loc)
        )
    }

    # nolint start: commas_linter
    expected <- tibble::tribble(
        ~grp1 , ~lbl    , ~x  , ~..tfrmt_row_grp_lbl ,
        "A"   , "a"     , "1" , FALSE                ,
        "A"   , "  a_1" , "2" , FALSE                ,
        "A"   , "b"     , NA  , TRUE                 ,
        "A"   , "  b_1" , "3" , FALSE                ,
        "B"   , "c"     , "4" , FALSE                ,
        "B"   , "  c_1" , "5" , FALSE
    )
    # nolint end

    out <- apply_tfrmt(
        df,
        mk_tfrmt(element_row_grp_loc("mixed", column_grps = "grp1")),
        mock = FALSE
    )
    expect_equal(
        dplyr::ungroup(out),
        expected,
        ignore_attr = TRUE
    )

    # "column" keeps every group in its own column
    out <- apply_tfrmt(
        df,
        mk_tfrmt(element_row_grp_loc("column")),
        mock = FALSE
    )
    expect_identical(names(out), c("grp1", "grp2", "lbl", "x"))
    expect_false(any(startsWith(out$lbl, " ")))
})

test_that("mixed location renders a two-column stub in gt", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~trt , ~param , ~value ,
        "A"   , "a"   , "a"   , "x"  , "n"    , 1      ,
        "A"   , "a"   , "a_1" , "x"  , "n"    , 2
    )
    # nolint end

    gt_out <- tfrmt(
        group = c(grp1, grp2),
        label = lbl,
        column = trt,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(frmt("x"))
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc("mixed", column_grps = "grp1")
        ),
        col_plan = col_plan(Group = grp1, Label = lbl, everything())
    ) %>%
        print_to_gt(df)

    boxhead <- gt_out[["_boxhead"]]
    expect_identical(boxhead$var[boxhead$type == "stub"], c("grp1", "lbl"))
    expect_false("grp2" %in% boxhead$var)
    expect_identical(
        as.character(unlist(gt_out[["_stubhead"]]$label)),
        c("Group", "Label")
    )
})

test_that("mixed location splits three groups at column_grps", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~grp3 , ~lbl , ~ord , ~trt , ~param , ~value ,
        "A"   , "a"   , "i"   , "l1" , 1    , "x"  , "n"    , 1      ,
        "A"   , "a"   , "j"   , "l2" , 2    , "x"  , "n"    , 2      ,
        "A"   , "b"   , "k"   , "l3" , 3    , "x"  , "n"    , 3      ,
        "B"   , "c"   , "m"   , "l4" , 4    , "x"  , "n"    , 4
    )
    # nolint end

    mk_tfrmt <- function(column_grps, ...) {
        tfrmt(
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
                ...,
                label_loc = element_row_grp_loc(
                    "mixed",
                    column_grps = column_grps
                )
            )
        )
    }

    # one column group: grp2 and grp3 are indented with the label
    out <- apply_tfrmt(df, mk_tfrmt("grp1"), mock = FALSE)
    expect_identical(names(out), c("grp1", "lbl", "x", "..tfrmt_row_grp_lbl"))
    expect_identical(
        out$lbl,
        c(
            "a", "  i", "    l1", "  j", "    l2", "b", "  k", "    l3",
            "c", "  m", "    l4"
        )
    )

    # two column groups: only grp3 is indented with the label
    out <- apply_tfrmt(df, mk_tfrmt(c("grp1", "grp2")), mock = FALSE)
    expect_identical(
        names(out),
        c("grp1", "grp2", "lbl", "x", "..tfrmt_row_grp_lbl")
    )
    expect_identical(
        out$lbl,
        c("i", "  l1", "j", "  l2", "k", "  l3", "m", "  l4")
    )

    # column_grps can be given in any order
    expect_identical(
        apply_tfrmt(df, mk_tfrmt(c("grp2", "grp1")), mock = FALSE),
        out
    )

    # post_space rows are added after each column group block
    out <- apply_tfrmt(
        df,
        mk_tfrmt(
            "grp1",
            row_grp_structure(
                group_val = list(grp1 = ".default"),
                element_block(post_space = "---")
            )
        ),
        mock = FALSE
    )
    expect_identical(
        out$lbl,
        c(
            "a", "  i", "    l1", "  j", "    l2", "b", "  k", "    l3",
            "    --", "c", "  m", "    l4"
        )
    )
    expect_identical(out$grp1, c(rep("A", 9), rep("B", 3)))
})

test_that("mixed location indents every group when col_plan drops the column groups", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~grp3 , ~lbl , ~ord , ~trt , ~param , ~value ,
        "A"   , "a"   , "i"   , "l1" , 1    , "x"  , "n"    , 1      ,
        "A"   , "b"   , "j"   , "l2" , 2    , "x"  , "n"    , 2
    )
    # nolint end

    mk_tfrmt <- function(label_loc) {
        tfrmt(
            group = c(grp1, grp2, grp3),
            label = lbl,
            column = trt,
            param = param,
            value = value,
            sorting_cols = ord,
            col_plan = col_plan(-ord, -grp1),
            body_plan = body_plan(
                frmt_structure(frmt("x"))
            ),
            row_grp_plan = row_grp_plan(label_loc = label_loc)
        )
    }

    out <- apply_tfrmt(
        df,
        mk_tfrmt(element_row_grp_loc("mixed", column_grps = "grp1")),
        mock = FALSE
    )
    expect_identical(
        out$lbl,
        c("a", "  i", "    l1", "b", "  j", "    l2")
    )
    expect_equal(
        out,
        apply_tfrmt(df, mk_tfrmt(element_row_grp_loc("indented")), mock = FALSE),
        ignore_attr = TRUE
    )
})

test_that("mixed location keeps column spanners alongside the two-column stub", {
    # nolint start: commas_linter
    df <- tibble::tribble(
        ~grp1 , ~grp2 , ~lbl  , ~span     , ~trt      , ~param , ~value ,
        "A"   , "a"   , "a_1" , "Active"  , "low"     , "n"    , 1      ,
        "A"   , "a"   , "a_1" , "Active"  , "high"    , "n"    , 2      ,
        "A"   , "a"   , "a_1" , "Placebo" , "Placebo" , "n"    , 3
    )
    # nolint end

    gt_out <- tfrmt(
        group = c(grp1, grp2),
        label = lbl,
        column = c(span, trt),
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(frmt("x"))
        ),
        row_grp_plan = row_grp_plan(
            label_loc = element_row_grp_loc("mixed", column_grps = "grp1")
        ),
        col_plan = col_plan(
            Group = grp1,
            Term = lbl,
            span_structure(span = c(Active)),
            Placebo
        )
    ) %>%
        print_to_gt(df)

    boxhead <- gt_out[["_boxhead"]]
    expect_identical(boxhead$var[boxhead$type == "stub"], c("grp1", "lbl"))
    expect_identical(
        as.character(unlist(gt_out[["_stubhead"]]$label)),
        c("Group", "Term")
    )
    expect_true("Active" %in% gt_out[["_spanners"]]$spanner_label)
})
