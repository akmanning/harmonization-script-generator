# Milestone 2: Harmonization Definition Format

Implements SPEC section 2.3 (harmonization target definition): the YAML
definition format, a JSON-schema-style validator, and CSV<->YAML converters.
None of this reads subject-level phenotype data — a harmonization definition
only describes target variable names, types, codings, and derivation rules.

Every example below has been run against the real reference instance —
`inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv` (the 41-variable
TOPMed Prediabetes v1.7 dictionary) and its converted
`inst/harmonizations/topmed_prediabetes_v1.7.yaml` — so the numbers and
messages shown are actual values, not illustrative placeholders.

```r
pkgload::load_all(".")   # or library(hsgen) once installed
```

---

## 1. The definition format (SPEC section 2.3)

A harmonization definition is a plain nested list — in R, whatever
[`read_definition()`](../R/definition_yaml.R) / `yaml::read_yaml()` returns —
with three top-level parts: a `harmonization` metadata block, an ordered
`variables` list (order = output column order), and an optional
`blanking_rules` list. See `inst/harmonizations/topmed_prediabetes_v1.7.yaml`
for the shipped reference instance, or SPEC section 2.3 for the annotated
schema.

Two controlled vocabularies back the validator:

```r
DEFINITION_VARIABLE_TYPES
#> [1] "categorical" "continuous"  "character"   "string"

DEFINITION_RULE_TYPES
#> [1] "map_values"               "recode_sex"               "unit_convert"
#> [4] "any_of"                   "case_when_generic"        "flag_with_exclusion_list"
#> [7] "conditional_value"        "threshold_flag"           "prior_exam_composite"
#> [10] "constant"                 "not_available_fill"
```

---

## 2. Reading and validating a definition

```r
def <- read_definition("inst/harmonizations/topmed_prediabetes_v1.7.yaml")

length(def$variables)
#> [1] 41

def$harmonization[c("name", "version")]
#> $name
#> [1] "TOPMed_Prediabetes"
#> $version
#> [1] "1.7"
```

`read_definition()` calls [`assert_valid_definition()`](../R/definition_schema.R)
by default, so a malformed file fails fast at read time. To inspect
validation results without throwing, call [`validate_definition()`](../R/definition_schema.R)
directly — it returns `valid` plus one located, human-readable message per
problem:

```r
validate_definition(def)
#> $valid
#> [1] TRUE
#> $errors
#> character(0)
```

### What the validator catches

```r
bad <- def
bad$variables[[1]]$type <- "float"                      # not in DEFINITION_VARIABLE_TYPES
bad$variables[[2]]$name <- bad$variables[[1]]$name       # duplicate name

validate_definition(bad)$errors
#> [1] "variables[1] (Cohort): invalid type 'float' (must be one of: categorical, continuous, character, string)"
#> [2] "variables[2] (Cohort): duplicate variable name 'Cohort'"
```

The validator also catches: a missing `harmonization.name`/`version`, an
empty `variables` list, an unknown `derivation.rule` (must be one of
`DEFINITION_RULE_TYPES`), a non-string-list `tags` field, a `blanking_rules`
entry missing `when`/`set_na`, and a `set_na` target that names a variable or
tag group that doesn't exist anywhere in `variables`.

[`assert_valid_definition()`](../R/definition_schema.R) wraps the same check
and `stop()`s with all errors joined into one message — this is what
`read_definition()`/`write_definition()` call internally:

```r
assert_valid_definition(bad)
#> Error: Invalid harmonization definition:
#>   - variables[1] (Cohort): invalid type 'float' (must be one of: categorical, continuous, character, string)
#>   - variables[2] (Cohort): duplicate variable name 'Cohort'
```

---

## 3. Writing a definition

[`write_definition()`](../R/definition_yaml.R) validates (by default) and
serializes to YAML, preserving variable and blanking-rule order exactly as
given:

```r
tmp <- tempfile(fileext = ".yaml")
write_definition(def, tmp)
identical(read_definition(tmp), def)
#> [1] TRUE
```

---

## 4. CSV <-> YAML converters

The flat CSV format (9 mechanical columns: `variable_pattern, example_exam1,
exam_specific, type, description, units, coding, missing_convention,
conditional_rules`) is what gets shared with the working group.
[`import_definition_csv()`](../R/definition_csv.R) /
[`export_definition_csv()`](../R/definition_csv.R) are deliberately
*generic, format-only* conversions — no trait- or cohort-specific knowledge.
They do **not** infer `tags`, `derivation`, or `blanking_rules` from free
text; that enrichment requires domain knowledge of the specific trait list
(see section 5 below).

### Import

```r
def <- import_definition_csv(
  "inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv",
  name = "TOPMed_Prediabetes",
  version = "1.7",
  date = "2026-08-19",
  contacts = list("amanning@broadinstitute.org"),
  label = "Prediabetes"
)

length(def$variables)
#> [1] 41

def$variables[[8]][c("name", "type", "description", "coding", "missing_convention")]
#> $name
#> [1] "T2D_self_report_EX"
#> $type
#> [1] "categorical"
#> $description
#> [1] "Self-reported T2D at exam"
#> $coding
#> $coding$`0`
#> [1] "No T2D"
#> $coding$`1`
#> [1] "T2D"
#> $missing_convention
#> [1] "-9 = Missing"
```

A `coding` cell like `"0 = No T2D; 1 = T2D"` is parsed into the ordered map
shown above via [`parse_coding_cell()`](../R/definition_csv.R); a cell that
isn't cleanly `code = label` throughout (e.g. a free-text placeholder like
`'e.g. "ARIC", "FHS"'`) is kept as the raw string, since `coding` is
deliberately polymorphic (map or string).

### Export

```r
tmp <- tempfile(fileext = ".csv")
export_definition_csv(def, tmp)
readLines(tmp, n = 2)
#> [1] "variable_pattern,example_exam1,exam_specific,type,description,units,coding,missing_convention,conditional_rules"
#> [2] "Cohort,Cohort,No,String,Cohort label,,\"e.g. \"\"ARIC\"\", \"\"FHS\"\"\",,"
```

`example_exam1` is accepted on import but not stored (it's 100% mechanically
derivable from `name` + `visit_placeholder`, substituting exam 1) and is
regenerated fresh on export.

---

## 5. Trait-specific enrichment: `tags`, `derivation`, `blanking_rules`

The generic CSV importer intentionally stops at the flat columns. Turning
the v1.7 CSV's free-text `conditional_rules`/`description` cells into
structured `tags` + `derivation` + `blanking_rules` is a one-off, trait-aware
authoring step, done once in
[`data-raw/convert_topmed_prediabetes_v1.7.R`](../data-raw/convert_topmed_prediabetes_v1.7.R)
(not part of the reusable package API) to produce the shipped
`inst/harmonizations/topmed_prediabetes_v1.7.yaml`. Re-running it is
idempotent:

```bash
Rscript data-raw/convert_topmed_prediabetes_v1.7.R
#> Wrote inst/harmonizations/topmed_prediabetes_v1.7.yaml ( 41 variables )
```

Read that script's comments for the line-by-line justification (each
enrichment decision cites the exact source CSV cell it's drawn from) — e.g.
`T2D_self_report_EX`, `T2D_physician_diagnosis_EX`, `T2D_treatment_EX`, and
`Reported_T2D_EX` all share one `t2d_glycemic` tag because their
`conditional_rules` cells are byte-identical, and `FG_EX`'s `derivation`
(`conditional_value`, gated on `Fast_EX == 1`) is lifted directly from SPEC
section 2.3's own worked example.

---

## 6. Full round trip (CSV -> YAML -> CSV)

```r
Sys.setenv(HSGEN_APP_DATA = tempfile("hsgen_demo_"))
pkgload::load_all(".")

def <- import_definition_csv(
  "inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv",
  name = "TOPMed_Prediabetes", version = "1.7"
)
stopifnot(validate_definition(def)$valid, length(def$variables) == 41)

yaml_path <- tempfile(fileext = ".yaml")
write_definition(def, yaml_path)
def2 <- read_definition(yaml_path)
stopifnot(identical(def, def2))

csv_path <- tempfile(fileext = ".csv")
export_definition_csv(def2, csv_path)
stopifnot(file.exists(csv_path))

message("Milestone 2 round trip: PASS")
```

---

## 7. Running the test suite

```bash
Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat", filter = "definition")'
```

Covers `test-definition_schema.R`, `test-definition_yaml.R`, and
`test-definition_csv.R` (71 tests total as of this writing). Run the full
suite (`testthat::test_dir("tests/testthat")`, no filter) to include every
other milestone's tests too.
