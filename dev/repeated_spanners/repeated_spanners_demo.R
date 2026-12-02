# Demo: the same spanner label repeated under several parent spanners
#
#   Visit  | Placebo                 | Drug A 10 mg            | Drug A 20 mg
#          |   n  Mean  95 % CI      |   n  Mean  95 % CI      |   n  Mean  95 % CI
#          |              LL    UL   |              LL    UL   |              LL    UL
#
# "95 % CI" appears once under each treatment, and carries a footnote.
#
# On main, spanners were grouped by label, so the three "95 % CI" spanners became
# one spanner that gt gathered together: the CI columns were pulled out of their
# treatments and the treatment spanners were duplicated
# (repeated_spanners_demo_main.pdf). Now each run of adjacent columns gets its
# own spanner (repeated_spanners_demo.pdf).
#
# Run from the package root.

devtools::load_all() # this branch's tfrmt, not the installed version
library(dplyr)

# Change from baseline by visit and treatment: n, mean and Wald 95 % CI
summ <- tibble::tribble(
  ~ord, ~visit,    ~trt,           ~n, ~mean, ~sd,
  1,    "Week 4",  "Placebo",      84, -1.2,  4.1,
  1,    "Week 4",  "Drug A 10 mg", 86, -3.4,  4.4,
  1,    "Week 4",  "Drug A 20 mg", 85, -4.1,  4.2,
  2,    "Week 8",  "Placebo",      81, -1.5,  4.3,
  2,    "Week 8",  "Drug A 10 mg", 83, -4.0,  4.6,
  2,    "Week 8",  "Drug A 20 mg", 82, -5.2,  4.5,
  3,    "Week 12", "Placebo",      78, -1.8,  4.4,
  3,    "Week 12", "Drug A 10 mg", 80, -4.6,  4.8,
  3,    "Week 12", "Drug A 20 mg", 79, -6.0,  4.7
) |>
  mutate(se = sd / sqrt(n))

ard <- summ |>
  reframe(
    ci_span = c(NA, NA, "95 % CI", "95 % CI"),
    stat = c("n", "Mean", "LL", "UL"),
    param = c("n", "mean", "ll", "ul"),
    value = c(n, mean, mean - 1.96 * se, mean + 1.96 * se),
    .by = c(ord, visit, trt)
  )

spanner_spec <- tfrmt(
  label = visit,
  column = c(trt, ci_span, stat),
  param = param,
  value = value,
  sorting_cols = ord,
  body_plan = body_plan(
    frmt_structure(group_val = ".default", label_val = ".default", frmt("xx.x")),
    frmt_structure(group_val = ".default", label_val = ".default", n = frmt("xx"))
  ),
  footnote_plan = footnote_plan(
    footnote_structure(
      "Wald confidence interval for the mean change from baseline.",
      column_val = list(ci_span = "95 % CI")
    )
  ),
  col_plan = col_plan(
    visit,
    span_structure(trt = "Placebo", stat = c(n, Mean)),
    span_structure(trt = "Placebo", ci_span = "95 % CI", stat = c(LL, UL)),
    span_structure(trt = "Drug A 10 mg", stat = c(n, Mean)),
    span_structure(trt = "Drug A 10 mg", ci_span = "95 % CI", stat = c(LL, UL)),
    span_structure(trt = "Drug A 20 mg", stat = c(n, Mean)),
    span_structure(trt = "Drug A 20 mg", ci_span = "95 % CI", stat = c(LL, UL)),
    -ord
  )
)

spanner_gt <- print_to_gt(spanner_spec, ard)
spanner_gt

# Render to PDF via docorator (LaTeX engine, needs TinyTeX: tinytex::install_tinytex())
library(docorator)

spanner_doc <- as_docorator(
  spanner_gt,
  display_name = "repeated_spanners_demo",
  display_loc = "dev/repeated_spanners",
  header = fancyhead(
    fancyrow(left = "Protocol: DEMO-001", right = doc_pagenum()),
    fancyrow(center = "Table 14.2.2 Change from Baseline by Visit and Treatment"),
    fancyrow(center = "Full Analysis Set")
  ),
  footer = fancyfoot(
    fancyrow(left = "Repeated spanner label (\"95 % CI\") under each treatment spanner"),
    fancyrow(left = doc_path(), right = doc_datetime())
  ),
  tbl_stub_pct = 0.15, # the visit column only needs a little width
  save_object = FALSE
)

render_pdf(spanner_doc)
