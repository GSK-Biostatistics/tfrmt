# Extracted from test-apply_page_plan.R:1139

# test -------------------------------------------------------------------------
adsl <- pharmaverseadam::adsl |>
        dplyr::filter(SAFFL == "Y")
adae <- pharmaverseadam::adae |>
        dplyr::filter(SAFFL == "Y", TRTEMFL == "Y")
adae <- adae |>
        dplyr::filter(AESOC %in% unique(AESOC)[1:3]) |>
        dplyr::group_by(AESOC) |>
        dplyr::filter(AEDECOD %in% unique(AEDECOD)[1:3]) |>
        dplyr::ungroup()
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
