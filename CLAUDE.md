# Harmonization Script Generator

R Shiny app that generates data extraction and data cleaning R Markdown scripts for
dbGaP phenotype harmonization (TOPMed T2D Working Group). Runs on Terra/AnVIL.

**The authoritative specification is `docs/SPEC.md`. Read it fully before writing code.**

## Repository contents

- `docs/SPEC.md` — full project specification (inputs, app tabs, generated artifacts,
  rule library, acceptance criteria, known decisions D1-D7).
- `inst/examples/ARIC/` — 7 exam-specific variable mapping CSVs (the reference
  project; schema in SPEC section 2.1, incl. the `source_type` vocabulary).
- `inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv` — the reference
  harmonization target (41 variables); convert to the YAML definition format
  (SPEC section 2.3) as an early task.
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
