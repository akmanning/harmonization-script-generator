# Harmonization Script Generator

R Shiny app that generates data extraction and data cleaning R Markdown scripts for
dbGaP phenotype harmonization (TOPMed T2D Working Group). Runs on Terra/AnVIL.

**The authoritative specification is `docs/SPEC.md`. Read it fully before writing code.**

## Repository contents

- `docs/SPEC.md` — full project specification (inputs, app tabs, generated artifacts,
  rule library, acceptance criteria, known decisions D1-D15).
- `docs/PLAN_category_definitions_and_gap_filler.md` — the milestone 7-12 plan
  (category-level definitions, category mapping slices, the Gap Filler tab).
- `inst/examples/ARIC/` — 7 exam-specific variable mapping CSVs (the reference
  project; schema in SPEC section 2.1, incl. the `source_type` vocabulary).
- `inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv` — the reference
  harmonization target (41 variables); `topmed_prediabetes_v1.7.yaml` is its
  converted YAML definition (SPEC section 2.3).
- `inst/harmonizations/categories/` — the category library:
  `variable_category_<category_name>.yaml`, one category-level definition per
  file (D8/D9). Categories compose into study definitions
  (`compose_definitions()`, core `dbGAP_variables` always included, D15);
  Target-editor saves are kind-aware (D12: category files keep the library
  naming, study files save as `{name}_v{version}.yaml` with `sources:`).
  Regenerate the split files with `data-raw/split_prediabetes_categories.R`.
  Per-category exam-mapping CSVs are named `..._exam<N>_<category>.csv` (D14)
  and compose into one study mapping per exam.
- PIC-SURE trait source (D16, `docs/MILESTONE_13_PICSURE.md`): the extraction
  script can pull trait data from the PIC-SURE API (`picsure` R adapter)
  instead of dbGaP files — `R/picsure_config.R`,
  `R/generate_extraction_picsure.R`, `inst/templates/picsure_*`. Default
  output for `dbgap_files` must stay byte-identical.
- Decision registry (D17): `R/decision_registry.R` — `get_decision()` /
  `register_decision()` / `validate_decision_registry()` share mapping rows
  through a git-hosted CSV registry (`docs/SPEC.md` D17).
- `reference/` — the two legacy Jupyter notebooks (R kernel) this app replaces.
  Read them to understand the extraction and cleaning workflow being generated,
  including embedded-image documentation. Do not reuse their code verbatim; several
  cells are truncated by copy-paste.

## Key constraints

- App is metadata-only: it never reads subject-level phenotype data.
- Cohort-generic and harmonization-generic: no trait names or cohort specifics
  hard-coded outside `inst/` data files.
- Generated Rmds run on Terra (gsutil available); templates in `inst/templates/`,
  rules as YAML data, not generated free-form code.
- Test data for ingestion: NCBI public metadata at
  https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/
  (public files, no credentials; safe for CI).

## Suggested build order (milestones)

1. Ingestion: data_dict + var_report parsers, SQLite catalog, NCBI + GCS + local
   fetch paths, variable search. Demo: search "waist" on phs000280.v9.p3.
2. Harmonization definition format: YAML schema, validator, CSV<->YAML converters;
   convert the v1.7 CSV.
3. Mapping CSV parser + validation suite against catalog + definition.
4. Rule library + code generation with unit tests per rule type.
5. Rmd templates + Generate tab; ARIC round-trip (SPEC acceptance 1-2).
6. Shiny UI assembly: Target editor (with variable search/detail panel),
   Mapping review, Rule editor, Coverage report.

Run `testthat` after every milestone; acceptance criteria are in SPEC section 7.
