#' Element Row Group Location
#'
#'
#' @param location Location of the row group labels. Specifying 'indented'
#'  combines all group and label variables into a single column with each
#'  sub-group indented under its parent. 'spanning' retains the highest level
#'  group variable, printed as a spanning header, and combines all remaining
#'  group and label variables into a single column with sub-groups indented.
#'  'column' prints each group variable side-by-side in its own stub column.
#'  'mixed' prints the group variables named in `column_grps` in their own stub
#'  columns and combines the remaining group variables with the label variable
#'  in a single column, with sub-groups indented. The 'noprint' option allows
#'  the user to suppress group values from being printed. Finally, the
#'  'gtdefault' option allows users to use the 'gt' defaults for styling
#'  multiple group columns. Note that footnotes cannot yet be attached to
#'  group values printed in their own stub column ('column', or the
#'  `column_grps` of 'mixed').
#' @param indent A string of the number of spaces you want to indent
#' @param column_grps Required when `location = "mixed"` and must be `NULL` for
#'  every other location. A character vector naming the group variables to
#'  print side-by-side in their own stub columns. These must be the leading
#'  (highest) levels of `group`, given in any order; every remaining group
#'  variable is indented with the label.
#'
#' @seealso [row_grp_plan()] for more details on how to group row group
#'  structures, [row_grp_structure()] for more details on how to specify row
#'  group structures, [element_block()] for more details on how to specify
#'  spacing between each group.
#'
#'  \href{https://gsk-biostatistics.github.io/tfrmt/articles/row_grp_plan.html}{Link
#'  to related article}
#'
#' @returns element_row_grp_loc object
#'
#'
#' @export
#'
#'
#' @examples
#'
#' tfrmt_spec <- tfrmt(
#'     group = c(grp1, grp2),
#'     label = label,
#'     param = param,
#'     value = value,
#'     column = column,
#'     row_grp_plan = row_grp_plan(
#'         label_loc = element_row_grp_loc(
#'             location = "noprint"
#'         )
#'     ),
#'     body_plan = body_plan(
#'         frmt_structure(
#'             frmt("xx")
#'         )
#'     )
#' )
#'
#' ## grp1 in its own column, grp2 indented with label in a second column
#' tfrmt_spec <- tfrmt(
#'   group = c(grp1, grp2),
#'   label = label,
#'   param = param,
#'   value = value,
#'   column = column,
#'   row_grp_plan = row_grp_plan(
#'     label_loc = element_row_grp_loc(
#'       location = "mixed",
#'       column_grps = "grp1"
#'     )
#'   ),
#'   body_plan = body_plan(
#'     frmt_structure(frmt("xx"))
#'   )
#' )
#'
#' @section Images: Here are some example outputs:
#'
#'  \if{html}{\out{ `r "<img src=\"https://raw.githubusercontent.com/GSK-Biostatistics/tfrmt/main/images/tfrmt-row_group_plan-cropped.jpg\" alt=\"Examples showing the difference between the row group locations\" style=\"width:100\\%;\">"` }}
#'
element_row_grp_loc <- function(
    location = c(
        "indented",
        "spanning",
        "column",
        "mixed",
        "noprint",
        "gtdefault"
    ),
    indent = "  ",
    column_grps = NULL
) {
    location <- match.arg(location)

    if (location == "mixed" && is.null(column_grps)) {
        rlang::abort(
            "`column_grps` must be supplied when `location = \"mixed\"`",
            class = "_tfrmt_invalid_row_grp_loc_grps"
        )
    }

    if (location != "mixed" && !is.null(column_grps)) {
        rlang::abort(
            "`column_grps` can only be used when `location = \"mixed\"`",
            class = "_tfrmt_invalid_row_grp_loc_grps"
        )
    }

    if (
        !is.null(column_grps) &&
            (!is.character(column_grps) ||
                length(column_grps) == 0 ||
                anyNA(column_grps) ||
                !all(nzchar(column_grps)))
    ) {
        rlang::abort(
            "`column_grps` must be a character vector of group variable names",
            class = "_tfrmt_invalid_row_grp_loc_grps"
        )
    }

    structure(
        c(
            list(location = location, indent = indent),
            # only stored when supplied so existing specs (and their JSON) are unchanged
            purrr::compact(list(column_grps = column_grps))
        ),
        class = c("element_row_grp_loc", "element")
    )
}

is_element_row_grp_loc <- function(x) {
    inherits(x, "element_row_grp_loc")
}

#' Does the row group location print group variables in their own stub columns?
#'
#' True for "column" (every group variable) and "mixed" (the leading
#' `column_grps`). Takes the location string rather than the element because
#' the page plan functions only receive the string.
#'
#' @param location row group location string, e.g. `label_loc$location`
#'
#' @noRd
row_grp_loc_has_grp_cols <- function(location) {
    length(location) == 1 && location %in% c("column", "mixed")
}

#' Get the group variables printed as their own stub columns
#'
#' @param element_row_grp_loc element_row_grp_loc object
#' @param group symbolic list of grouping
#'
#' @return character vector of group variable names: all of `group` for
#'   "column", the `column_grps` for "mixed", and empty otherwise
#' @noRd
row_grp_loc_column_grps <- function(element_row_grp_loc, group) {
    group_chr <- unname(purrr::map_chr(group, rlang::as_label))

    switch(
        element_row_grp_loc$location %||% "",
        column = group_chr,
        mixed = intersect(group_chr, element_row_grp_loc$column_grps),
        character(0)
    )
}

#' Get the group variables the "mixed" location folds into the label column
#'
#' @param element_row_grp_loc element_row_grp_loc object
#' @param group symbolic list of grouping
#'
#' @return character vector of group variable names: those not in
#'   `column_grps` for "mixed", and empty otherwise
#' @noRd
row_grp_loc_indented_grps <- function(element_row_grp_loc, group) {
    if (!identical(element_row_grp_loc$location, "mixed")) {
        return(character(0))
    }
    group_chr <- unname(purrr::map_chr(group, rlang::as_label))
    setdiff(group_chr, element_row_grp_loc$column_grps)
}


#' Element block
#'
#' @param post_space Values to show in a new line created after the group block
#' @param fill Whether to recycle the value of `post_space` to match width of the data. Defaults to `TRUE`
#'
#' @return element block object
#'
#' @seealso [row_grp_plan()] for more details on how to group row group
#'   structures, [row_grp_structure()] for more details on how to specify row group
#'   structures, [element_row_grp_loc()] for more details on how to
#'   specify whether row group titles span the entire table or collapse.
#'
#' @export
#'
#' @examples
#'
#' tfrmt_spec <- tfrmt(
#'     group = grp1,
#'     label = label,
#'     param = param,
#'     value = value,
#'     column = column,
#'     row_grp_plan = row_grp_plan(
#'         row_grp_structure(
#'             group_val = ".default",
#'             element_block = element_block(
#'                 post_space = "   "
#'             )
#'         )
#'     ),
#'     body_plan = body_plan(
#'         frmt_structure(
#'             frmt("xx")
#'         )
#'     )
#' )
#'
element_block <- function(post_space = c(NULL, " ", "-"), fill = TRUE) {
    structure(
        list(
            post_space = post_space,
            fill = fill
        ),
        class = c("element_block", "element")
    )
}

is_element_block <- function(x) {
    inherits(x, "element_block")
}

check_element_block <- function(
    element_block,
    arg = rlang::caller_arg(element_block),
    call = rlang::caller_env(),
    allow_null = FALSE
) {
    if (!missing(element_block)) {
        if (is_element_block(element_block)) {
            return(invisible(NULL))
        }

        if (allow_null && is.null(element_block)) {
            return(invisible(NULL))
        }
    }

    rlang::stop_input_type(
        element_block,
        "an element_block object",
        allow_null = allow_null,
        arg = arg,
        call = call
    )
}

element_stub <- function(
    collapse_ord = vars(),
    collapse_into = vars(),
    remove_dups = NULL
) {
    structure(
        list(
            collapse_ord = collapse_ord,
            collapse_into = collapse_into,
            remove_dups = remove_dups
        ),
        class = c("element_stub", "element")
    )
}

element_label <- function(..., wrap_txt = 30) {
    structure(
        list(...) %>%
            c(wrap_txt = wrap_txt),
        class = c("element_label", "element")
    )
}

is_element_label <- function(x) {
    inherits(x, "element_label")
}
