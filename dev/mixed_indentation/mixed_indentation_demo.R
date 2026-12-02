# Demo of the mixed column/indented row group layout:
#   element_row_grp_loc(location = "column", column_grps = ..., indented_grps = ...)
# Run from the package root on the mixed-indentation branch.

devtools::load_all() # this branch's tfrmt, not the installed version
library(dplyr)

# Example AE data: SOC > HLGT > PT. Summary rows have PT == the group they summarise.
ae <- tibble::tribble(
  ~AEBODSYS,           ~AEHLGT,               ~AETERM,               ~ord,
  "Cardiac disorders", "Cardiac arrhythmias", "Cardiac arrhythmias", 1,
  "Cardiac disorders", "Cardiac arrhythmias", "Atrial fibrillation", 2,
  "Cardiac disorders", "Cardiac arrhythmias", "Bradycardia",         3,
  "Cardiac disorders", "Heart failures",      "Heart failures",      4,
  "Cardiac disorders", "Heart failures",      "Cardiac failure",     5,
  "Nervous system",    "Headaches",           "Headaches",           6,
  "Nervous system",    "Headaches",           "Migraine",            7,
  "Nervous system",    "Headaches",           "Tension headache",    8
) |>
  tidyr::crossing(TRT = c("Placebo", "Active"), param = c("n", "pct")) |>
  mutate(value = if_else(param == "n", ord + 1, round(100 * (ord + 1) / 86, 1)))

ae_spec <- tfrmt(
  group = c(AEBODSYS, AEHLGT),
  label = AETERM,
  column = TRT,
  param = param,
  value = value,
  sorting_cols = ord,
  body_plan = body_plan(
    frmt_structure(
      group_val = ".default", label_val = ".default",
      frmt_combine("{n} {pct}", n = frmt("xx"), pct = frmt("(xx.x)"))
    )
  ),
  row_grp_plan = row_grp_plan(
    row_grp_structure(group_val = list(AEBODSYS = ".default"), element_block(post_space = " ")),
    # AEBODSYS side-by-side in its own column; AEHLGT indented with AETERM
    label_loc = element_row_grp_loc(
      location = "column",
      column_grps = "AEBODSYS",
      indented_grps = "AEHLGT"
    )
  ),
  col_plan = col_plan(
    "System Organ Class" = AEBODSYS,
    "HLGT / Preferred Term" = AETERM,
    Placebo, Active,
    -ord
  )
)

ae_gt <- print_to_gt(ae_spec, ae)
ae_gt

# Render to PDF via docorator (LaTeX engine, needs TinyTeX: tinytex::install_tinytex())
library(docorator)

ae_doc <- as_docorator(
  ae_gt,
  display_name = "mixed_indentation_demo",
  display_loc = "dev/mixed_indentation",
  header = fancyhead(
    fancyrow(left = "Protocol: DEMO-001", right = doc_pagenum()),
    fancyrow(center = "Table 14.3.1 Adverse Events by SOC, HLGT and Preferred Term"),
    fancyrow(center = "Safety Population")
  ),
  footer = fancyfoot(
    fancyrow(left = "Mixed column/indented row group layout (element_row_grp_loc)"),
    fancyrow(left = doc_path(), right = doc_datetime())
  ),
  tbl_stub_pct = 0.5, # two stub columns (SOC + HLGT/PT), so give them more width
  save_object = FALSE
)

render_pdf(ae_doc)
