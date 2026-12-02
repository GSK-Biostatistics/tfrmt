# Mixed row group layout: API options

How should a user say "these group variables are side-by-side stub columns, the
rest are indented with the label in one column"?

All options are shown against the same layouts so they can be compared directly.

---

## Target layouts

Two levels: `group = c(AEBODSYS, AEHLGT)`, `label = AETERM`

```
System Organ Class | HLGT / Preferred Term | Placebo   | Active
Cardiac disorders  | Cardiac arrhythmias   | 10 (11.6) |  8 ( 9.5)
                   |   Atrial fibrillation |  6 ( 7.0) |  5 ( 6.0)
                   | Heart failures        |  3 ( 3.5) |  2 ( 2.4)
                   |   Cardiac failure     |  3 ( 3.5) |  2 ( 2.4)
Nervous system     | Headaches             |  7 ( 8.1) |  9 (10.7)
                   |   Migraine            |  2 ( 2.3) |  4 ( 4.8)
```

Three levels: `group = c(SOC, HLGT, HLT)`, `label = PT`

```
(L1)  SOC | HLGT / ··HLT / ····PT        one column level,  two indented levels
(L2)  SOC | HLGT | HLT / ··PT            two column levels, one indented level
```

Existing layouts, for reference:

```
(L3)  SOC / ··HLGT / ····HLT / ······PT   location = "indented"
(L4)  SOC | HLGT | HLT | PT               location = "column"
```

Each option below shows: Target (2 levels), L1, L2, and where possible L3/L4.

---

## Option 0: current PoC (baseline)

`element_row_grp_loc()` gains `column_grps` / `indented_grps` (character vectors).

```r
# Target
element_row_grp_loc(
  location      = "column",
  column_grps   = "AEBODSYS",
  indented_grps = "AEHLGT"
)

# L1
element_row_grp_loc("column", column_grps = "SOC")                 # rest inferred as indented
# L2
element_row_grp_loc("column", indented_grps = "HLT")               # rest inferred as columns
# L4 (unchanged)
element_row_grp_loc("column")
```

| Pros | Cons |
|---|---|
| Already implemented and tested on the branch | `location = "column"` is misleading for the indented groups |
| Strings serialise to JSON with no extra work | Layout is split across two arguments |
| Backward compatible | The label variable never appears; you must know it lands in the indented column |
| | "Column groups must come first" rule is invisible in the syntax |
| | Strings, whereas `group =` / `col_plan()` use bare names |

---

## Option 1: describe the stub columns directly — `stub_structure()`

A new helper in the style of `frmt_structure()`, `span_structure()`, etc. Each argument
is one stub column; several variables in one argument are nested in that column with
indentation.

```r
# Target
element_row_grp_loc(
  stub = stub_structure(
    AEBODSYS,
    c(AEHLGT, AETERM)
  )
)

# L1
stub = stub_structure(SOC, c(HLGT, HLT, PT))
# L2
stub = stub_structure(SOC, HLGT, c(HLT, PT))
# L3 — equivalent to location = "indented"
stub = stub_structure(c(SOC, HLGT, HLT, PT))
# L4 — equivalent to location = "column"
stub = stub_structure(SOC, HLGT, HLT, PT)
```

Optional names set stub column headers, using the same syntax as renaming in `col_plan()`:

```r
stub = stub_structure(
  "System Organ Class"    = AEBODSYS,
  "HLGT / Preferred Term" = c(AEHLGT, AETERM)
)
```

Validation examples:

```
✖ `stub_structure()` must list every group and label variable, in `group` order.
  Missing: HLT
✖ `stub_structure()` variables must follow the order of `group` then `label`.
  Found HLGT before SOC.
✖ Only the last stub column can contain more than one variable.
  Column 1 has: c(SOC, HLGT)
```

| Pros | Cons |
|---|---|
| The call looks like the output: one argument per printed column | New exported function to document and maintain |
| Label variable is explicit | Adds a `stub` argument (and possibly a second one on `row_grp_plan()`) — two places to configure the stub |
| Bare names, consistent with `group =`, `col_plan()`, `span_structure()` | Duplicates `"indented"` and `"column"` (L3/L4) — two ways to write the same layout |
| Internals unchanged (reduces to "first k groups are columns") | Cannot express `"spanning"`, `"noprint"`, `"gtdefault"`, so `location` can never be retired — two overlapping systems |
| | Header names could conflict with `col_plan()` renames — need a precedence rule |
| | JSON: `label_loc` must start storing quosures (today it only holds strings) |
| | Repeats variables already given in `group` / `label` |

Open questions:

1. Where does it live?
   - (a) `element_row_grp_loc(stub = stub_structure(...))` — smallest API change
   - (b) `row_grp_plan(..., stub = stub_structure(...))` — cleaner; `stub` replaces `label_loc`'s job
2. If `stub` is given, is `location` ignored, required to be `"column"`, or an error?
3. Header precedence: `stub_structure()` names win over `col_plan()`, or error if both are given?
4. Allow layouts like `stub_structure(c(SOC, HLGT), PT)` (indented levels then a column)? Proposed: no.

---

## Option 1b: list the stub columns in one argument — `stub_cols` (RECOMMENDED)

Option 1's explicitness with Option 0's footprint. A single new argument on
`element_row_grp_loc()`, only valid with `location = "column"`. It is a list with one
element per printed stub column; a character vector with several variables nests them in
that column with indentation. The label variable is listed explicitly.

```r
# Target
element_row_grp_loc(
  location  = "column",
  stub_cols = list("AEBODSYS", c("AEHLGT", "AETERM"))
)

# L1
element_row_grp_loc("column", stub_cols = list("SOC", c("HLGT", "HLT", "PT")))
# L2
element_row_grp_loc("column", stub_cols = list("SOC", "HLGT", c("HLT", "PT")))
# L3 / L4 — not used; existing API unchanged
element_row_grp_loc("indented")
element_row_grp_loc("column")
```

Validation examples:

```
✖ `stub_cols` can only be used when `location = "column"`.
✖ `stub_cols` must list every group and label variable, in `group` order.
  Missing: HLT
✖ Only the last element of `stub_cols` can contain more than one variable.
  Element 1 has: SOC, HLGT
```

| Pros | Cons |
|---|---|
| The call looks like the output: one list element per printed column | Strings, whereas `group =` / `col_plan()` use bare names (but consistent with `group_val` in other plans) |
| Label variable is explicit | `list(...)` + `c(...)` nesting is slightly more punctuation than Option 1 |
| One new argument, no new exported function | JSON: `ls_to_row_grp_plan()` uses `map(unlist)`, which would flatten the list — needs a one-line special case |
| No duplication: only valid with `"column"`, so `"indented"` / `"column"` keep one spelling each | Repeats variables already given in `group` / `label` |
| Headers stay in `col_plan()` — no precedence rule | |
| No breaking changes; internals unchanged (reduces to "first k groups are columns") | |

Open question:

1. Allow `list(c("SOC", "HLGT"), "PT")` (indented levels then a column)? Proposed: no.

---

## Option 2: layout string mini-language

`|` = next column, `>` = indented under.

```r
# Target
element_row_grp_loc(stub = "AEBODSYS | AEHLGT > AETERM")

# L1
stub = "SOC | HLGT > HLT > PT"
# L2
stub = "SOC | HLGT | HLT > PT"
# L3
stub = "SOC > HLGT > HLT > PT"
# L4
stub = "SOC | HLGT | HLT | PT"
```

| Pros | Cons |
|---|---|
| Most compact; visually close to the output | A new syntax to learn and document |
| Trivial JSON (one string) | No autocomplete / IDE support; typos only caught by tfrmt's parser |
| Describes all layouts | Variable names containing `\|` or `>` need escaping |
| | Unusual for R / tidyverse users |

---

## Option 3: a layout per group variable

`location` accepts a named list, one entry per group variable.

```r
# Target
element_row_grp_loc(
  location = list(AEBODSYS = "column", AEHLGT = "indented")
)

# L1
location = list(SOC = "column", HLGT = "indented", HLT = "indented")
# L2
location = list(SOC = "column", HLGT = "column", HLT = "indented")
# L3 / L4 — unchanged single-value form
location = "indented"
location = "column"
```

| Pros | Cons |
|---|---|
| Explicit decision per group variable | Label is still implicit |
| `list()` (not `c()`) keeps names through `jsonlite` | Order rule ("columns before indented") not visible; easy to write invalid combos, e.g. `SOC = "indented", HLGT = "column"` |
| Reuses existing vocabulary ("column", "indented") | `location` becomes either a string or a list — every `location == "column"` check in the code must normalise first |
| | Strings for variable names |

---

## Option 4: declare it in `col_plan()`

A `stub_indent()` helper used inside `col_plan()`.

```r
# Target
col_plan(
  "System Organ Class"    = AEBODSYS,
  "HLGT / Preferred Term" = stub_indent(AEHLGT, AETERM),
  everything()
)

# L1
col_plan(SOC, stub_indent(HLGT, HLT, PT), everything())
# L2
col_plan(SOC, HLGT, stub_indent(HLT, PT), everything())
```

| Pros | Cons |
|---|---|
| Layout sits next to stub order and headers — no header precedence issue | Mixes row-group layout into the column plan; `row_grp_plan` currently owns grouping |
| Least typing | `col_plan()` is tidyselect-based and already complex; new special case to handle |
| | Conflicts with `row_grp_plan(label_loc = ...)` — two places to configure the stub |
| | `col_plan()` is optional; users without one could not use the feature |

---

## Side-by-side summary

| | Looks like output | Label explicit | Bare names | Invalid combos hard to write | Duplicates existing layouts | API footprint |
|---|:-:|:-:|:-:|:-:|:-:|---|
| 0. `column_grps` / `indented_grps` | ✗ | ✗ | ✗ | ✗ | no | 2 args |
| 1. `stub_structure()` | ✓ | ✓ | ✓ | ✓ | yes | 1 exported function + 1–2 args |
| **1b. `stub_cols`** | **✓** | **✓** | **✗** | **✓** | **no** | **1 arg** |
| 2. Layout string | ✓ | ✓ | ✗ | ✓ | yes | 1 arg + mini-language |
| 3. Per-group `location` list | ✗ | ✗ | ✗ | ✗ | no | overloads `location` |
| 4. `col_plan()` helper | ✓ | ✓ | ✓ | ✓ | no | 1 exported function, in col_plan |

None of the options break existing specs.

## Recommendation

Option 1b (`stub_cols`). It keeps what makes Option 1 attractive — the call lists the
printed stub columns, label included — while adding a single argument: no new exported
function, no second way to write `"indented"` / `"column"`, and headers stay in
`col_plan()`. Switching from the PoC is cheap: all options reduce internally to "the
first k groups are columns, the rest are indented", so only `element_row_grp_loc()`,
validation, the JSON reader and tests change.

Option 1 (`stub_structure()`) was the earlier recommendation. It reads slightly better
(bare names, less punctuation), but it adds an exported function, duplicates existing
layouts and can never replace `location`, so it grows the API more than the feature
warrants.

Decision needed before reworking the PoC: the open question under Option 1b.
