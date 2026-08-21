# Milestone 3: Mapping CSV Parser + Validation Suite

Implements SPEC section 2.1 (variable mapping CSV format), section 3 tab 4
(Mapping upload & validation), and section 4.3 (the validation suite). Reads
one exam's mapping CSV, checks it against the ingested study catalog
(milestone 1) and the active harmonization definition (milestone 2), and
returns a structured findings report. Also generates a blank mapping-CSV
template from a definition. Still metadata-only - nothing here reads
subject-level phenotype data.

```r
pkgload::load_all(".")   # or library(hsgen) once installed
```

---

## 1. Design

**Parser / validator split.** [`parse_mapping_csv()`](../R/mapping_parse.R)
reads one CSV and handles everything that's a property of the *file itself*:
encoding, the section 2.1 column schema, and the `source_type` vocabulary.
[`validate_mapping()`](../R/mapping_validate.R) takes that parsed result plus
a harmonization definition and an open catalog connection, and runs every
section 4.3 check. Both layers emit the same structured finding shape, and
`validate_mapping()`'s report includes the parser's findings too - the app's
Mapping upload & validation tab renders one combined pass/fail table, not two.

Neither layer ever throws on a malformed file: a badly-formed legacy mapping
(missing columns, wrong encoding, stale accessions) still parses and
validates as far as it can, so the report actually shows the problems instead
of a single top-level error. This is deliberate - it's exactly the legacy
fixtures in `tests/fixtures/legacy_mappings/` (superseded copies of the ARIC
mapping CSVs, kept as validator regression material) that exercise this.

**Structured findings.** Every check ([`R/mapping_findings.R`](../R/mapping_findings.R))
returns a data.frame with columns `check_id`, `severity` (`error` / `warning`
/ `info`), `exam`, `row` (1-based into the mapping data, `NA` if not
row-specific), `column` (`NA` if not column-specific), and `message`. A
`data.frame`, not a list-of-lists, because it's what a DT table (SPEC's
Mapping upload & validation tab) and `dplyr` filtering both want directly.

**Check functions and IDs:**

| check_id | severity | catches |
|---|---|---|
| `parse_missing_columns` | error | a section 2.1 column absent from the file |
| `parse_invalid_source_type` | error | a `source_type` value outside the controlled vocabulary |
| `parse_non_utf8_encoding` | warning | the file isn't valid UTF-8 (re-read with the detected encoding) |
| `catalog_variable_missing` | error | a `variable_accession` not found in the ingested catalog |
| `catalog_varname_mismatch` | error | `variable_name` doesn't match the catalog's VARNAME for that phv |
| `catalog_dataset_mismatch` | error | `dataset_accession` doesn't match the phv's actual dataset |
| `catalog_stale_version` | warning | the phv resolves, but to an older version than the catalog's current one |
| `row_missing_final_fields` | error | a `dbgap_variable` row with a blank `final_variable_name`/`final_data_type` |
| `dataset_missing_merge_key` | error | a used dataset with no row selecting its `SUBJECT_ID` column |
| `row_unmapped_variable` | warning | a row with no `source_type` set yet |
| `definition_orphan_variable` | error | a `final_variable_name` not in the active definition (after exam expansion) |
| `definition_uncovered_variable` | warning | a definition target with no mapping row in this exam |
| `row_duplicate_final_name` | error | the same `final_variable_name` used twice |
| `row_invalid_r_name` | error | `make.names(final_variable_name) != final_variable_name` |
| `row_note_flagged` | warning | `note` contains `CAUTION`, `verify`, or `DO NOT USE` |
| `definition_checks_skipped` | info | exam couldn't be determined; definition checks skipped for this run |

`row_unmapped_variable` isn't named in SPEC section 4.3's bullet list, but is
needed to satisfy this milestone's own acceptance criterion that a
freshly-generated blank template validates with "only unmapped-variable
warnings" - every template row has no `source_type` yet by construction, so
this is exactly what fires (see section 5 below).

**Design decisions worth knowing about:**

- **`dataset_missing_merge_key` accepts *any* row selecting `SUBJECT_ID`, not
  only a `source_type == "merge_key"` row.** The real ARIC mapping files pull
  `SUBJECT_ID` from the `ARIC_Subject` dataset as a `dbgap_variable` row
  (renamed to the output column `dbGaP_Subject_ID`, via the dedicated
  subject-ID linkage step in SPEC section 4 step 4) and never give that
  dataset a separate `merge_key` row. Requiring a literal `merge_key` label
  would false-positive on every one of the 7 real ARIC exam files.
- **Catalog identity/version checks key off phv/pht *base* accessions**
  (before the first `.`), not the full versioned string. A dataset's own
  version drifts release to release just like a variable's does; comparing
  full strings for "does this row's `dataset_accession` match the phv's
  dataset" would produce a false `catalog_dataset_mismatch` on every stale
  row, double-counting what `catalog_stale_version` already reports once.
- **`study_accession` is a `validate_mapping()` argument, not inferred from
  the mapping's own `accession` column.** That column is itself one of the
  things that goes stale (a legacy file says `phs000280.v8.p2`; the catalog
  ingested `v9.p3`) - trusting it to *filter* the catalog lookup would hide
  every row behind a "not found" instead of a "stale" finding.
- **`trim_ws = FALSE` when reading the CSV.** `readr::read_csv()` trims
  whitespace from every cell by default, which would silently turn a
  leading-space typo like `" Reported_T2D_EX"` into a clean, valid name
  before the validator ever saw it. Every comparison that shouldn't care
  about whitespace (matching a variable name, checking a vocabulary value)
  trims explicitly instead.
- **Encoding detection is genuinely content-based** (`readr::guess_encoding()`),
  not a blanket assumption. Of the 7 legacy fixtures, 5 contain an actual
  invalid-UTF-8 byte (Windows-1252's ellipsis, `0x85`) and get the encoding
  warning; the Exam 4 fixture happens to be pure ASCII (valid UTF-8 as-is)
  and correctly gets none, even though it's a legacy file like the rest.

---

## 2. Parsing a mapping CSV

```r
parsed <- parse_mapping_csv("inst/examples/ARIC/ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv")

parsed$exam
#> [1] 4          # inferred from the filename's "Exam_4" token
names(parsed$data)
#> [1] "accession" "cohort_label" ... "source_type" "note"   # MAPPING_CSV_COLUMNS, always
parsed$columns_present
#> the columns that were actually in the source file (vs. filled in as all-NA)
parsed$findings
#> parse-level findings only (encoding / schema / vocabulary problems)
```

A legacy fixture shows the non-fatal-parsing behavior:

```r
legacy <- parse_mapping_csv("tests/fixtures/legacy_mappings/ARIC_Exam_1_dbGaP_variables_AMB_MAR_2025.csv")
legacy$encoding
#> [1] "windows-1252"
legacy$findings$check_id
#> [1] "parse_non_utf8_encoding"
```

## 3. Validating against the catalog + a definition

```r
def <- read_definition("inst/harmonizations/topmed_prediabetes_v1.7.yaml")
con <- open_catalog_db()   # assumes phs000280.v9.p3 has been ingested (milestone 1)

res <- validate_mapping(parsed, def, con = con)
res$valid
#> [1] TRUE
res$findings
#> zero-row for a clean file; one row per problem otherwise
```

Every one of the 7 real ARIC exam mapping CSVs
(`inst/examples/ARIC/ARIC_Exam_[1-7]_dbGaP_variables_revised_AUG2026.csv`)
validates with **zero errors** against the real, fully-ingested
`phs000280.v9.p3` catalog (SPEC acceptance criterion 3 / this milestone's own
acceptance list) - exams 1, 5, and 7 each carry one benign `row_note_flagged`
warning, matching decisions D2/D3/D4 already called out in SPEC section 8.

## 4. What the legacy fixtures prove

`tests/fixtures/legacy_mappings/` holds an earlier (pre-AUG2026,
`phs000280.v8.p2`) copy of the ARIC mapping CSVs, kept as validator
regression material - it should light up almost every check:

```r
legacy4 <- parse_mapping_csv("tests/fixtures/legacy_mappings/ARIC_Exam_4_dbGaP_variables_AMB_MAR_2025.csv")
res4 <- validate_mapping(legacy4, def, con = con)

table(res4$findings$check_id)
#> catalog_stale_version (34) - every one of the 34 mapped rows, v8.p2 accessions
#>                              against the current v9.p3 catalog, e.g.
#>                              phv00511998.v1.p2 -> phv00511998.v2.p3
#> definition_uncovered_variable - includes Prior_exam_diabetes_diagnosis(_gly):
#>                                  never mapped in the legacy file at all
#> row_invalid_r_name - '2hrG_E4' (leading digit) and ' Reported_T2D_EX'
#>                       (leading space, preserved because of trim_ws = FALSE)
#> parse_missing_columns - source_type/note didn't exist as columns yet
#> row_duplicate_final_name, definition_orphan_variable - further drift
#>                                                         from the current definition
```

Exam 5's legacy fixture specifically flags its two stale `CHM` dataset rows
(`phv00295245`/`phv00295244`, `v2.p2` -> current `v3.p3`). Exams 1, 2, 3, 6,
and 7's legacy fixtures each carry a genuine Windows-1252 byte and get
`parse_non_utf8_encoding`; Exam 4's does not, because (unusually for this
batch) it happens to contain zero non-ASCII bytes - see the design note above.

## 5. Blank mapping-CSV templates

```r
tmp <- tempfile(fileext = ".csv")
write_blank_mapping_template(def, exam = 4, path = tmp, accession = "phs000280.v9.p3", cohort_label = "ARIC")

res <- validate_mapping(parse_mapping_csv(tmp, exam = 4), def, con = con)
res$valid
#> [1] TRUE
unique(res$findings$check_id[res$findings$severity == "warning"])
#> [1] "row_unmapped_variable"    # one per target variable - none has a source_type yet
```

One row per definition variable (exam-expanded, definition order preserved
as the output column order), `final_variable_name`/`final_data_type`
pre-filled, `source_type` pre-filled `"derived"` only for variables that
declare a `derivation` rule. Every other column is left for the analyst
to fill in once dbGaP accessions are found.

---

## 6. Running the test suite

```bash
Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat", filter = "mapping")'
```

`test-mapping_parse.R`, `test-mapping_validate.R`, and `test-mapping_template.R`
are fast, offline, isolated-catalog unit tests (one per check function,
positive and negative cases, via `tests/testthat/helper-mapping.R`'s
`build_test_catalog()` - a direct-insert catalog fixture, not real XML, so
tests can construct exact phv/version/dataset combinations, including
deliberately stale ones).

`test-mapping_acceptance.R` reproduces this milestone's acceptance criteria
against the *real*, fully-ingested `phs000280.v9.p3` catalog (415 datasets,
~32k variables) - correct, but a multi-minute network operation, so it's
opt-in on top of the usual `skip_if_offline()`/`skip_on_cran()` gates:

```bash
HSGEN_RUN_FULL_ACCEPTANCE=true NOT_CRAN=true \
  Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat", filter = "mapping_acceptance")'
```

Run the full suite (`testthat::test_dir("tests/testthat")`, no filter) to
include every other milestone's tests too.
