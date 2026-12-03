#' Element Row Group Location
#'
#'
#' @param location Location of the row group labels. Specifying 'indented'
#'  combines all group and label variables into a single column with each
#'  sub-group indented under its parent. 'spanning' retains the highest level
#'  group variable, printed as a spanning header, and combines all remaining
#'  group and label variables into a single column with sub-groups indented.
#'  'column' prints each group variable side-by-side in its own stub column;
#'  use `column_grps` / `indented_grps` to instead fold some of them into the
#'  label column with indentation. The 'noprint' option allows the user to
#'  suppress group values from being printed. Finally, the 'gtdefault' option
#'  allows users to use the 'gt' defaults for styling multiple group columns.
#' @param indent A string of the number of spaces you want to indent
#' @param column_grps,indented_grps Only used when `location = "column"`.
#'  Character vectors naming the group variables to print side-by-side in their
#'  own stub columns (`column_grps`) and the group variables to fold into the
#'  label column, indented under their parent (`indented_grps`). Supply either
#'  or both; any group variable not named is assigned to the other set. Column
#'  groups must be the leading (highest) levels of `group`. If neither is
#'  supplied, all group variables are printed as columns.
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
#'       location = "column",
#'       column_grps = "grp1",
#'       indented_grps = "grp2"
#'     )
#'   ),
#'   body_plan = body_plan(
#'     frmt_structure(group_val = ".default", label_val = ".default", frmt("xx"))
#'   )
#' )
#'
#' @section Images: Here are some example outputs:
#'
#'  \if{html}{\out{ `r "<img src=\"https://raw.githubusercontent.com/GSK-Biostatistics/tfrmt/main/images/tfrmt-row_group_plan-cropped.jpg\" alt=\"Examples showing the difference between the row group locations\" style=\"width:100\\%;\">"` }}
#'
element_row_grp_loc <- function(
    location = c("indented", "spanning", "column", "noprint", "gtdefault"),
    indent = "  ",
    column_grps = NULL,
    indented_grps = NULL
) {
    location <- match.arg(location)

    for (arg in c("column_grps", "indented_grps")) {
        val <- get(arg)
        if (
            !is.null(val) &&
                (!is.character(val) ||
                    length(val) == 0 ||
                    anyNA(val) ||
                    !all(nzchar(val)))
        ) {
            stop("`", arg, "` must be a character vector of group variable names")
        }
    }

    if (
        location != "column" && !(is.null(column_grps) && is.null(indented_grps))
    ) {
        stop(
            "`column_grps` and `indented_grps` can only be used when `location = \"column\"`"
        )
    }

    overlap <- intersect(column_grps, indented_grps)
    if (length(overlap) > 0) {
        stop(
            "Group variables cannot be in both `column_grps` and `indented_grps`: ",
            toString(overlap)
        )
    }

    structure(
        c(
            list(location = location, indent = indent),
            # only stored when supplied so existing specs (and their JSON) are unchanged
            purrr::compact(
                list(column_grps = column_grps, indented_grps = indented_grps)
            )
        ),
        class = c("element_row_grp_loc", "element")
    )
}

is_element_row_grp_loc <- function(x) {
    inherits(x, "element_row_grp_loc")
}

#' Get the group variables printed as their own stub columns
#'
#' For `location = "column"`, resolves `column_grps` / `indented_grps` against
#' the group variables. Column groups are always the leading levels of `group`.
#'
#' @param element_row_grp_loc element_row_grp_loc object
#' @param group symbolic list of grouping
#'
#' @return character vector of group variable names (empty if location is not
#'   "column")
#' @noRd
row_grp_loc_column_grps <- function(element_row_grp_loc, group) {
    group_chr <- unname(purrr::map_chr(group, rlang::as_label))

    if (
        is.null(element_row_grp_loc) ||
            !identical(element_row_grp_loc$location, "column")
    ) {
        return(character(0))
    }

    column_grps <- element_row_grp_loc$column_grps
    indented_grps <- element_row_grp_loc$indented_grps

    if (is.null(column_grps)) {
        column_grps <- setdiff(group_chr, indented_grps)
    }

    intersect(group_chr, column_grps)
}

#' Does the "column" location fold any group variables into the label column?
#'
#' @noRd
row_grp_loc_has_indented <- function(element_row_grp_loc, group) {
    identical(element_row_grp_loc$location, "column") &&
        length(row_grp_loc_column_grps(element_row_grp_loc, group)) <
            length(group)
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
