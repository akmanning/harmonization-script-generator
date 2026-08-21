# Milestone 4: Cleaning Rule Library + Code Generation

Implements SPEC section 5.3 (the cleaning rule library): every rule type,
a `rules.yaml` loader/validator, and a rule-proposal engine that turns a
mapping row + observed dbGaP codes + the active harmonization definition's
coding table into a starting rule. Still metadata- and code-generation-only
- nothing here reads or touches subject-level phenotype data; every rule
compiles to a *string* of R code that a later milestone's cleaning Rmd
template will splice in and that runs on Terra, not here.

```r
pkgload::load_all(".")   # or library(hsgen) once installed
```

---

## 1. Design

**rules.yaml format.** A single file, keyed by exam and then by
`final_variable_name`:

```yaml
exams:
  "4":
    Fast_E4:
      rule: map_values
      input: Fast_E4
      mapping: {T: "-9"}
      na_to: "-9"
    INS_E4:                      # a sequence, not a single map, means "apply in order"
      - rule: unit_convert
        input: INS_E4
        factor: 6.945
      - rule: conditional_value
        value_from: INS_E4
        conditions: ["Fast_E4 == 1"]
```

A value is either one rule object (has a `rule` field) or an ordered
sequence of rule objects (a *chain*). Chains exist because a single target
variable can need more than one transformation - fasting insulin needs both
a unit conversion and the fasting-dependent conditional-NA pass - and
forcing that into one mega-rule-type would stop being generic. Column
names inside a rule (`input`/`output`/`inputs`/`value_from`) are whatever
name that column already has *after* extraction: a `dbgap_variable` mapping
row is renamed to its `final_variable_name` at extraction, and a `helper`
row is renamed to `<VARNAME>_derive_<target>` (SPEC section 4 step 2).

**Codegen architecture: one pure function per rule type, glued together.**
[`R/rule_library.R`](../R/rule_library.R) has one `compile_<type>(rule,
output)` function per SPEC 5.3 rule type. Each is a pure function - given a
rule's parameters, it returns a character scalar of R code - with no
knowledge of any particular harmonization definition's trait or column
names. Every compiler emits a `df <- df %>% dplyr::mutate(...)` block
against a data frame conventionally named `df` (matching the per-variable
block structure SPEC section 5 step 3 describes: before-table, transform,
after-table), with a leading `#` comment naming the rule type and what it
did. [`compile_rule()`](../R/rule_library.R) dispatches on the rule's
`rule` field; [`compile_rule_entry()`](../R/rule_library.R) handles the
chain form by compiling each step and gluing the blocks together with a
blank line, defaulting every step's `output` to the entry's own
`final_variable_name` key.

**Expression safety: allow-list, not block-list.**
[`validate_expression()`](../R/rule_expr.R) is what makes a `conditions`,
`exclude_if`, or `case_when_generic` `when` string safe to splice directly
into generated code. It parses the string into an R syntax tree and walks
it, requiring every function/operator call to be one of a fixed dozen
(comparisons, `&`/`|`/`!`, arithmetic, `is.na`, `c`, `%in%`, parentheses)
and every bare symbol to be either a recognized literal (`TRUE`, `NA`, ...)
or a name in an explicit `allowed_columns` list the caller supplies. This is
an allow-list specifically because a block-list (reject `system`, `eval`,
...) can never be complete; here, anything not on the list - `system(...)`,
`::`, `$`, `[[`, assignment - simply isn't a recognized call and is
rejected. `compile_rule()` always passes `allowed_columns` through for the
two rule types with free-form expressions (`case_when_generic`,
`conditional_value`); every other rule type's column-shaped fields
(`input`, `inputs`, `output`, ...) go through the cheaper
[`assert_valid_identifier()`](../R/rule_expr.R) check instead (must be a
single syntactically valid R name), which closes the same injection door
for fields that are structured, not free text.

**Rule-proposal engine.** [`propose_rule()`](../R/rule_proposal.R) diffs a
source dbGaP variable's *observed* catalog codes against the *target*
definition variable's coding table. A code that already matches a target
coding key needs no mapping. What's left over ("residual" codes) is
resolved with two small, generic heuristics for the common dbGaP yes/no
survey convention, not a hardcoded trait rule: an `N`/`No`-like residual
code maps to whichever target coding key's label reads as "no"/"none"; a
`Y`/`Yes`-like code maps to the other key if the target is binary, or to a
key labeled "unspecified"/"not specified" if the target has more than two
categories (the treatment-style case); anything else (`U`, `T`, ...) maps
to the target type's missing-value code. See section 5 below for both
worked examples from this milestone's acceptance criteria.

**The rule library, one row per SPEC 5.3 bullet:**

| `rule` | what it does |
|---|---|
| `map_values` | recode named codes to named values; codes not listed pass through unchanged; real `NA` -> `na_to` |
| `recode_sex` | alias of `map_values` (same compiler, different label) - `{F: "2", M: "1"}` |
| `unit_convert` | `input * factor` / `input / factor`, or an arbitrary safety-checked `expression` |
| `any_of` | OR-composite across named inputs; an optional "all inputs missing" branch (with its own missing-code vocabulary, not just real `NA`) |
| `case_when_generic` | arbitrary `when -> value` cases over named columns, with an `else` |
| `flag_with_exclusion_list` | yes/no + free-text qualifier column, excluding listed qualifier strings; always emits a qualifier frequency table |
| `conditional_value` | `value_from` passed through only when all `conditions` hold and no `exclude_if` condition fires |
| `threshold_flag` | `input <op> threshold -> true_value`, else `false_value` |
| `prior_exam_composite` | composite across 2+ prior-exam status inputs (both "T" -> NA; either positive -> 1; else 0) |
| `constant` | every row gets one fixed value |
| `not_available_fill` | every row gets the type's missing-value convention (or an explicit override) |

**Design decisions worth knowing about:**

- **`na_to`/`na_value` handle real `NA`; unrecognized-but-present codes go
  in the rule's own mapping/list instead.** `map_values`'s `T: "-9"` for
  Fast_E4 and `na_to: "-9"` are two different things: the first handles the
  *observed* code `"T"`, the second handles an actually-missing cell.
  Collapsing them (e.g. "any unmapped code becomes `na_to`") would have
  silently reassigned `Fast_E4`'s legitimate `"0"`/`"1"` codes to `"-9"`,
  since they're not explicitly listed in the mapping either.
- **`conditional_value`'s `exclude_if` generalizes the legacy notebook's
  T2D-indicator override.** The harmonization definition's declared
  `derivation` for `FG_EX` is just `conditions: [Fast_EX == 1]`, but the
  actual notebook (and this milestone's acceptance criteria) also force
  `FG_E4`/`RNDGL_E4`/`INS_E4` to `NA` whenever *any* T2D indicator is
  positive, independent of fasting status. `exclude_if` is a second,
  OR-combined condition list checked after the primary `conditions`
  AND-combined list, so this is one generic mechanism rather than a
  `FG_EX`-specific rule type.
- **`compile_rule_entry()`'s chain form, not a bigger rule type, for
  multi-step variables.** Insulin needing both `unit_convert` and
  `conditional_value` could have been a bespoke `insulin_rule` - instead
  a rules.yaml value can just be a YAML sequence of any existing rule
  types, so the *existing* library covers it with zero new code.
- **`propose_rule()` only proposes for categorical targets with a coding
  table.** Continuous targets (unit mismatches, say) aren't in scope for
  this milestone's proposal engine; `propose_rule()` returns `NULL` for
  them rather than guessing.

---

## 2. Compiling a single rule

```r
rule <- list(rule = "map_values", input = "Fast_E4", mapping = list(T = "-9"), na_to = "-9")
code <- compile_rule(rule, output = "Fast_E4")
cat(code)
```
```
# map_values: recode raw codes to the harmonized value set
df <- df %>%
  dplyr::mutate(Fast_E4 = dplyr::case_when(
    is.na(Fast_E4) ~ "-9",
    Fast_E4 == "T" ~ "-9",
    TRUE ~ as.character(Fast_E4)
  ))
```

That's a plain string - `compile_rule()` never touches data. Running it
against a synthetic tibble (exactly the codes the FAST0841/Fast_E4
acceptance criterion specifies: `{0, 1, T}` plus a real `NA`):

```r
df <- data.frame(Fast_E4 = c("0", "1", "T", NA))
env <- new.env(); env$df <- df
eval(parse(text = code), envir = env)
print(env$df)
```
```
  Fast_E4
1       0
2       1
3      -9
4      -9
```

`0`/`1` (not in the `mapping`) pass through unchanged; `T` maps to `-9` via
the mapping; the real `NA` maps to `-9` via `na_to`.

## 3. Rule chains: one variable, multiple steps

`inst/examples/ARIC/rules.yaml`'s `INS_E4` entry is a two-step chain:

```r
rules <- read_rules("inst/examples/ARIC/rules.yaml")
ins_code <- compile_rule_entry(rules$exams[["4"]][["INS_E4"]], output = "INS_E4")
cat(ins_code)
```
```
# unit_convert: INS_E4 * 6.945 (citation: PMC6501531 / NIDDK (D2) - NOT x6 as used in the legacy notebook)
df <- df %>%
  dplyr::mutate(INS_E4 = INS_E4 * 6.945)

# conditional_value: INS_E4 passed through only when its conditions hold
df <- df %>%
  dplyr::mutate(INS_E4 = dplyr::case_when(
    is.na(INS_E4) ~ NA_real_,
    !((Fast_E4 == 1)) ~ NA_real_,
    ((T2D_self_report_E4 == 1) | (T2D_physician_diagnosis_E4 == 1) | (T2D_treatment_E4 == 1) | (T2D_treatment_E4 == 2) | (T2D_treatment_E4 == 3) | (T2D_treatment_E4 == 4) | (Reported_T2D_E4 == 1)) ~ NA_real_,
    TRUE ~ INS_E4
  ))
```

```r
df <- data.frame(
  INS_E4 = c(10, 10), Fast_E4 = c(1, 0),
  T2D_self_report_E4 = c(0, 0), T2D_physician_diagnosis_E4 = c(0, 0),
  T2D_treatment_E4 = c(0, 0), Reported_T2D_E4 = c(0, 0)
)
env <- new.env(); env$df <- df
eval(parse(text = ins_code), envir = env)
print(env$df)
```
```
  INS_E4 Fast_E4 T2D_self_report_E4 T2D_physician_diagnosis_E4 T2D_treatment_E4
1  69.45       1                  0                          0                0
2     NA       0                  0                          0                0
  Reported_T2D_E4
1               0
2               0
```

Row 1 (`10` uIU/mL, fasting) converts to `69.45` pmol/L and passes through -
`10 * 6.945`, **not** the legacy notebook's `10 * 6 = 60` (D2). Row 2 isn't
fasting, so the second step blanks it to `NA` regardless of the already-converted value.

## 4. The full ARIC Exam 4 `rules.yaml` fixture

```r
rules <- read_rules("inst/examples/ARIC/rules.yaml")
res <- validate_rules(rules)
res$valid
#> [1] TRUE
nrow(res$findings)
#> [1] 0

compiled <- compile_rules_for_exam(rules, 4)
length(compiled)
#> [1] 22
names(compiled)
#>  [1] "Cohort"                            "Cohort_Phase"
#>  [3] "Cohort_ID"                         "T2D_self_report_E4"
#>  [5] "T2D_physician_diagnosis_E4"        "T2D_treatment_E4"
#>  [7] "Reported_T2D_E4"                   "CA_E4"
#>  [9] "T1D_E4"                            "SDM_E4"
#> [11] "AGE_lt_25_E4"                      "PRG_E4"
#> [13] "Sex"                               "Fast_E4"
#> [15] "PBF_E4"                            "HbA1c_E4"
#> [17] "FG_E4"                             "RNDGL_E4"
#> [19] "INS_E4"                            "TwohrG_E4"
#> [21] "Prior_exam_diabetes_diagnosis"     "Prior_exam_diabetes_diagnosis_gly"
```

Every one of those 22 entries actually compiled without error to get that
`res$valid == TRUE` - `validate_rules()` runs each entry through
`compile_rule_entry()` under the hood (see section 1's design notes on
milestone 3's structured-findings pattern, reused here).

**`CA_E4`: `flag_with_exclusion_list`**, seeded from the ~113 non-melanoma
skin-cancer site strings in `reference/ARIC_Data_cleaning_AMB_MAY25.ipynb`
cell 33:

```r
cat(compiled$CA_E4)
```
```
# flag_with_exclusion_list: yes/no + free-text qualifier, excluding listed qualifiers
df <- df %>%
  dplyr::mutate(CA_E4 = dplyr::case_when(
    PHXB6F_derive_CA_E4 == "N" ~ "0",
    is.na(PHXB6F_derive_CA_E4) | PHXB6F_derive_CA_E4 != "Y" ~ "-9",
    PHXB6G_derive_CA_E4 %in% c("BACK SKIN", "ARM", "BACK MOLE", [... 113 exclusion strings from rules.yaml ...], "UPPER LIP/SKIN") ~ "0",
    TRUE ~ "1"
  ))

# qualifier frequency table (extend exclusion_list above as needed)
print(table(df$PHXB6G_derive_CA_E4[df$PHXB6F_derive_CA_E4 == "Y"], useNA = "always"))
```

```r
df <- data.frame(
  PHXB6F_derive_CA_E4 = c("N", "U", "Y", "Y"),
  PHXB6G_derive_CA_E4 = c(NA, NA, "BASAL CELL FACE", "MELANOMA"),
  stringsAsFactors = FALSE
)
env <- new.env(); env$df <- df
eval(parse(text = compiled$CA_E4), envir = env)
print(env$df)
```
```

BASAL CELL FACE        MELANOMA            <NA> 
              1               1               0 
  PHXB6F_derive_CA_E4 PHXB6G_derive_CA_E4 CA_E4
1                   N                <NA>     0
2                   U                <NA>    -9
3                   Y     BASAL CELL FACE     0
4                   Y            MELANOMA     1
```

The frequency table (`print()`'d as the generated code's own side effect,
above the returned data frame) shows exactly what an analyst extending the
exclusion list would see - one `Y`/qualifier pair per row, `<NA>` for the
`N`/`U` rows whose qualifier was never asked. `"BASAL CELL FACE"` is on the
exclusion list, so it clears to `"0"`; `"MELANOMA"` is not (real cancer, so
`"1"`); `"U"` (unknown yes/no) blanks to `"-9"` before the qualifier is even
consulted.

**`FG_E4`: `conditional_value` with the T2D-indicator override:**

```r
cat(compiled$FG_E4)
```
```
# conditional_value: GLU_E4 passed through only when its conditions hold
df <- df %>%
  dplyr::mutate(FG_E4 = dplyr::case_when(
    is.na(GLU_E4) ~ NA_real_,
    !((Fast_E4 == 1)) ~ NA_real_,
    ((T2D_self_report_E4 == 1) | (T2D_physician_diagnosis_E4 == 1) | (T2D_treatment_E4 == 1) | (T2D_treatment_E4 == 2) | (T2D_treatment_E4 == 3) | (T2D_treatment_E4 == 4) | (Reported_T2D_E4 == 1)) ~ NA_real_,
    TRUE ~ GLU_E4
  ))
```

```r
df <- data.frame(
  GLU_E4 = c(100, 100, NA, 100),
  Fast_E4 = c(1, 0, 1, 1),
  T2D_self_report_E4 = c(0, 0, 0, 1),
  T2D_physician_diagnosis_E4 = c(0, 0, 0, 0),
  T2D_treatment_E4 = c(0, 0, 0, 0),
  Reported_T2D_E4 = c(0, 0, 0, 0)
)
env <- new.env(); env$df <- df
eval(parse(text = compiled$FG_E4), envir = env)
print(env$df)
```
```
  GLU_E4 Fast_E4 T2D_self_report_E4 T2D_physician_diagnosis_E4 T2D_treatment_E4
1    100       1                  0                          0                0
2    100       0                  0                          0                0
3     NA       1                  0                          0                0
4    100       1                  1                          0                0
  Reported_T2D_E4 FG_E4
1               0   100
2               0    NA
3               0    NA
4               0    NA
```

Row 1: fasting, glucose present, no T2D indicator - passes through. Row 2:
not fasting - `NA`. Row 3: glucose missing - `NA`. Row 4: fasting *and*
glucose present, but `T2D_self_report_E4 == 1` - the override still blanks
it, exactly like `reference/ARIC_Data_cleaning_AMB_MAY25.ipynb` cell 47.
`RNDGL_E4` uses the identical `exclude_if` list with `conditions:
["Fast_E4 == 0"]` - FG's complement.

## 5. The rule-proposal engine

Both examples are this milestone's own acceptance criteria, run against a
small in-memory definition with `Fast_EX` (binary: `{0: No, 1: Yes}`) and
`T2D_treatment_EX` (five categories, one labeled "...medication not
specified"):

```r
def <- list(
  harmonization = list(
    name = "Test_Harmonization", version = "1.0", visit_placeholder = "_EX",
    missing_codes = list(categorical = "-9", continuous = NA)
  ),
  variables = list(
    list(name = "Fast_EX", type = "categorical", exam_specific = TRUE,
         coding = list(`0` = "No", `1` = "Yes")),
    list(name = "T2D_treatment_EX", type = "categorical", exam_specific = TRUE,
         coding = list(`0` = "no treatment", `1` = "oral hypoglycemic agent (OHA)",
                       `2` = "insulin", `3` = "OHA+insulin",
                       `4` = "diabetes treatment, medication not specified"))
  )
)

row <- list(variable_name = "FAST0841", final_variable_name = "Fast_E4")
proposed <- propose_rule(row, exam = 4, observed_codes = c("0", "1", "T"), definition = def)
str(proposed)
```
```
List of 4
 $ rule   : chr "map_values"
 $ input  : chr "FAST0841"
 $ mapping:List of 1
  ..$ T: chr "-9"
 $ na_to  : chr "-9"
```

`0` and `1` already match `Fast_EX`'s coding keys, so only the residual
code `T` gets a proposed mapping - straight to the categorical missing
code, since `T` doesn't look like a yes/no token.

```r
row2 <- list(variable_name = "MSRA08F", final_variable_name = "T2D_treatment_E4")
proposed2 <- propose_rule(row2, exam = 4, observed_codes = c("N", "Y", "U"), definition = def)
str(proposed2)
```
```
List of 4
 $ rule   : chr "map_values"
 $ input  : chr "MSRA08F"
 $ mapping:List of 3
  ..$ N: chr "0"
  ..$ Y: chr "4"
  ..$ U: chr "-9"
 $ na_to  : chr "-9"
```

None of `N`/`Y`/`U` are `T2D_treatment_EX`'s numeric keys, so all three are
residual: `N` -> the key labeled "no treatment" (`0`); `Y` -> the key
labeled "...medication not specified", since the target has more than two
categories (`4`); `U` -> the categorical missing code (`-9`). This is
exactly SPEC section 5.3's `map_values` treatment example (`{N: "0", Y:
"4"}`), arrived at generically rather than hardcoded.

## 6. Expression safety

```r
tryCatch(
  compile_rule(list(rule = "case_when_generic",
                     cases = list(list(when = "system('rm -rf /')", value = "1"))),
               output = "x"),
  error = function(e) conditionMessage(e)
)
```
```
[1] "disallowed function call 'system' in expression 'system('rm -rf /')'"
```

```r
tryCatch(
  compile_rule(list(rule = "conditional_value", value_from = "GLU_EX",
                     conditions = list("Made_Up_Column == 1")),
               output = "FG_E4", allowed_columns = c("GLU_EX", "Fast_EX")),
  error = function(e) conditionMessage(e)
)
```
```
[1] "unknown column 'Made_Up_Column' referenced in expression 'Made_Up_Column == 1'"
```

Both are `stop()`s raised out of `compile_rule()` itself - a malformed
condition never reaches the point of being written into a generated
script. `validate_rules()` (section 4) surfaces the same failures as
structured findings instead of raised errors, for the app's Rule editor tab.

---

## 7. Running the test suite

```bash
Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat", filter = "rule")'
```

`test-rule_expr.R` covers `validate_expression()` in isolation (allowed
expressions, unknown columns, disallowed calls, malformed parses,
assignment rejection). `test-rule_library.R` has one `expect_snapshot()` of
the emitted code plus one execution test (`eval()` against a synthetic
tibble via `tests/testthat/helper-rules.R`'s `run_rule_code()`) per rule
type, including every scenario from this milestone's acceptance list
(insulin `*6.945` not `*6`, TG `/88.57`, the skin-cancer exclusion cases,
prior-exam-composite's T/missing cases). `test-rules_yaml.R` covers the
loader/validator plus a fixture test that loads and compiles the entire
shipped ARIC `rules.yaml`. `test-rule_proposal.R` reproduces the FAST0841
and MSRA08F acceptance cases exactly. Snapshots default to
`skip_on_cran()`, so run with `NOT_CRAN=true` to actually execute them (a
first run records the baseline in `tests/testthat/_snaps/rule_library.md`
and passes; a later run compares against it):

```bash
NOT_CRAN=true Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat", filter = "rule")'
```

Run the full suite (`testthat::test_dir("tests/testthat")`, no filter) to
include every other milestone's tests too.
