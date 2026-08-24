# Milestone 5: Rmd generation (extraction + cleaning + companions)

Implements SPEC sections 4 and 5: the generator that turns a mapping CSV, a
harmonization definition, a rules file, and a project config into runnable,
self-contained R Markdown scripts - the artifact the whole app exists to
produce, and the replacement for the two hand-maintained notebooks.

## Design

### Script model (`R/script_model.R`)

The intermediate representation between generator inputs and emitted text is
a **`script_model`**: `kind`, `title`, a named `params` list (becomes the Rmd
YAML `params:` block), and an ordered `chunks` list of `chunk_md()` /
`chunk_r()` entries. `render_script_model()` serializes it (labels sanitized
and deduped). Builders return `list(model, plan, findings)` so generation
problems surface as the same structured findings data.frame milestone 3 uses.

### Template set (`inst/templates/`)

All whisker, `{{{...}}}` (no HTML escaping), rendered by `render_template()`:

- `functions.R` - **static, copied verbatim** next to the generated scripts
  and unit-tested directly (`test-functions_template.R`). Contains
  `bind_rows_with_coercion()` (the function the legacy notebook pasted 9
  times, twice truncated), `acquire_file()` / `deliver_output()` (the
  data_mode switch), `read_dbgap_tsv()` (`comment = "#"`),
  `assert_varnames_present()`, `missingness_table()`,
  `check_duplicate_ids()`, `expand_file_pattern()` (placeholder expansion +
  filename sanitization - a `N/A` phase label cannot become a path
  separator).
- `rmd_shell.Rmd.tmpl` - YAML header (title, params) + body.
- Extraction snippets: `extraction_intro.md`, `extraction_setup.R`,
  `dataset_acquisition.R`, `merge_datasets.R`, `linkage_merge.R`,
  `extraction_qc.R`, `extraction_outputs.R`.
- Cleaning snippets: `cleaning_intro.md`, `cleaning_setup.R`,
  `attendance.R`, `variable_block.R`, `blanking_rule.R`,
  `cleaning_outputs.R`.
- `README.md.tmpl` - the generated project README (run order, params,
  decision defaults).

### Params design (both Rmds re-runnable, SPEC acceptance 6)

- **`data_mode: gsutil | local`** - the central switch. `gsutil` (default)
  copies inputs with `gsutil cp` and delivers outputs to buckets (Terra);
  `local` resolves the *same relative paths* under local root directories.
  One helper (`acquire_file(relpath, data_mode, root, workdir)`) makes every
  chunk mode-agnostic, and `local` is what lets CI execute the generated
  scripts against synthetic fixtures.
- Extraction params: `exam, cohort, analyst, date_string, data_mode,
  dbgap_root, output_root, workdir, functions_path, raw_dd_file`.
- Cleaning params: those plus `phase`, `attendance_mode`
  (`keep_all`/`filter`, Decision D1 - runtime-switchable, default from
  config), `output_dd_file`.
- Defaults are baked from the project `config.yaml` (SPEC 2.4, new:
  `read_project_config()` / `validate_project_config()`, reference instance
  in `inst/examples/ARIC/config.yaml`): consent groups (`{suffix, tag}`),
  the dbGaP file path template, the Subject-ID linkage file spec, output
  subdirs, attendance mode.

### Extraction generation (`R/generate_extraction.R`, SPEC section 4)

`extraction_plan()` groups extraction-relevant mapping rows
(dbgap_variable/helper/merge_key) by dataset and resolves per dataset: one
relpath per consent group (config template), the VARNAME select set, and the
rename map. Helper columns resolve to `VARNAME_derive_<target>` names via (1)
an explicit `*_derive_*` token in the row's note, (2) a matching column
referenced by the exam's rules, else (3) the raw VARNAME plus a
`helper_name_unresolved` warning. The dataset named in the config `linkage`
block is planned separately - its dbGaP-added ID column has no phv, so a
dedicated chunk reads the MULTI file, selects
`dbGaP_Subject_ID + SUBJECT_ID`, and left-joins after the dataset full-join
(mapping rows pointing at that dataset are satisfied by the linkage merge).

`build_extraction_script_model()` assembles: intro -> setup (libraries,
`source(functions.R)`) -> per-dataset acquisition chunks (consent-group file
vector from config, `read_dbgap_tsv`, `bind_rows_with_coercion`,
`assert_varnames_present`, select + rename) -> `full_join` reduce on
`Subject_ID` with per-frame dims -> linkage merge -> QC chunk (consent-group
row counts, duplicate-ID check, missingness table) -> outputs
(`{COHORT}_Exam{X}_raw_dataframe_{ANALYST}_{DATE}.csv` + the raw data
dictionary, both delivered to `raw_data/`) -> `sessionInfo()`.

The raw data dictionary is generated **at generation time** from the mapping
(+ catalog types/units when a connection is passed) by
`build_raw_data_dictionary()`; the script only checks it exists and delivers
it - the generated scripts never need the XML bundle at runtime.

### Cleaning generation (`R/generate_cleaning.R`, SPEC section 5)

`build_cleaning_script_model()` assembles: setup (load raw df + raw dd from
`raw_data/`) -> attendance chunk (D1; emitted when the configured attendance
variable exists, runtime-switchable) -> **variable blocks in definition
order**, each with before-table(s) on the rule's input columns
(`table(useNA="always")` for categoricals, `summary()` for continuous),
the transformation, an after-table, and a `stopifnot()` allowed-value
assertion (definition coding + missing code) where feasible -> blanking
rules (definition `blanking_rules`, group tags resolved to expanded column
names, applied **after** all blocks: derive first, blank last) -> final
column-set check + `select()` in definition order -> output file named by
`expand_file_pattern(output_file_pattern)` -> output data dictionary
delivery -> `sessionInfo()`.

Transformation resolution per variable: the exam's rules.yaml entry, else
the definition's `derivation` (exam-expanded via `_EX` substitution), else
an auto `not_available_fill` for `source_type = not_available` rows, else a
documented direct copy (when extraction produces the column), else a
`cleaning_rule_missing` warning. Rule inputs are cross-checked against the
column universe extraction + definition produce; unknown inputs become a
`rule_input_unknown` warning finding *and* a WARNING comment in the emitted
block; an uncompilable rule becomes an error finding plus a generated
`stop()` so the script fails loudly instead of silently skipping a variable.

`build_output_data_dictionary()` (SPEC 5.4) emits one row per output column:
name, type, units, coding, missing convention, source pht/phv/VARNAME,
transformation (human-readable rule summary, e.g. the D2 `x 6.945` with its
citation), and the definition description.

### Orchestrator (`R/generate_scripts.R`)

`generate_scripts(mapping_paths, definition, rules, config, out_dir, ...)`
writes per exam: `{COHORT}_Exam{X}_extraction.Rmd`, `..._cleaning.Rmd`, the
raw and output data dictionary CSVs; plus one `functions.R` and a `README.md`
(run order, params, D1/D2 defaults). Returns the file list and the combined
findings.

### Synthetic fixture generator (`R/fixture_generator.R`)

`generate_synthetic_fixtures(mapping, config, out_dir, exam, n, seed, con)`
reads the ingested catalog and writes, for every mapped dataset x consent
group, a `.txt.gz` at the exact template-derived relative path with dbGaP
`#` header lines, real VARNAMEs, enum codes sampled by observed var_report
counts, continuous draws from mean/sd clamped to observed min/max,
missingness from the null fraction, overlapping per-consent-group subject
pools, and a deliberate type wobble (numeric-only codes in c1, a forced
non-numeric code like FAST0802's `T` in c2) to exercise
`bind_rows_with_coercion`. The config's linkage MULTI file is synthesized
too. Seeded and reproducible; RNG state restored on exit. No subject-level
dbGaP data is read or reproduced.

## Tests (all green: 543 pass / 0 fail)

- `test-functions_template.R` - direct unit tests of every functions.R
  helper (type-mismatch coercion, NA-fill typing, local acquire/deliver,
  `#`-comment reading, VARNAME assertions, missingness, duplicate IDs,
  pattern expansion incl. the `N/A` sanitization).
- `test-project_config.R` - shipped ARIC config round-trip, validator
  locations, ARIC path-template expansion (dataset + MULTI linkage).
- `test-script_model.R` - params YAML, chunk order, label sanitization, no
  HTML escaping.
- `test-generate_extraction.R` - plan grouping/renames/linkage separation,
  all three helper-resolution paths, full Rmd content assertions.
- `test-generate_cleaning.R` - definition-order blocks, before/after +
  assertions, derive-then-blank ordering, definition-derivation and
  not_available fallbacks, unknown-input findings, attendance modes, output
  data dictionary content.
- `test-generate_scripts.R` - end-to-end generation from the shipped ARIC
  exam-4 reference project (dataset coverage, PHXB6F/G helper renames from
  rules, D2 6.945, blanking expansion, 41-row output dd), plus catalog
  enrichment of the raw dd.
- `test-fixture_generator.R` - fixture shape/values/wobble/reproducibility,
  and the **round-trip**: fixtures -> `generate_scripts()` -> execute the
  generated extraction Rmd (`knitr::purl`, `data_mode = "local"`) -> raw CSV
  -> execute the generated cleaning Rmd -> cleaned CSV with exact definition
  column order, valid codings, FG derivation + blanking verified.

Run:

```bash
NOT_CRAN=true Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat")'
```

## Known gaps surfaced (not buried) by generation findings

Generating all 7 ARIC exams from the shipped reference inputs reports,
by design:

- ~~`rule_input_unknown` (exam 4): the rules' `Prior_exam_diabetes_diagnosis`
  inputs were not present in the revised exam-4 mapping CSV~~ - **fixed**:
  the DERIVE13 `DIABTS03` (V1, phv00204753) and DERIVE37 `DIABTS34` (V3,
  phv00204899) helper rows (plus their merge keys) are now in the exam-4
  mapping, extracted as `DIABTS03_derive_Prior_exam_diabetes_diagnosis` /
  `DIABTS34_derive_...` per the SPEC helper-naming convention, and the
  exam-4 rule's inputs were renamed to match. Only the `_gly` variant still
  reports unknown inputs (its glycemic-derived per-exam status columns are a
  documented later step).
- `rule_compile_error` (exams 1-3, 5-7): rules.yaml currently covers exam 4
  only, so the definition's `prior_exam_composite` derivation (which has no
  per-exam inputs by nature) cannot compile for the other exams.
- `helper_name_unresolved` (e.g. exam-4 `GTAA1AHM`/`GTAA3AHM`): notes say
  only "Input to a derived variable above" and no rule references a
  `*_derive_*` column for them; they keep their VARNAMEs.
- `cleaning_rule_missing`: definition variables not yet mapped/ruled for
  exams without rules coverage.

These are exactly the states the Rule editor and Coverage report tabs
(milestone 6) exist to fix interactively.
