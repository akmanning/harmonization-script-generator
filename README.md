# hsgen — dbGaP Phenotype Harmonization Script Generator

R Shiny app (and supporting `hsgen` package) that generates data extraction
and data cleaning R Markdown scripts for dbGaP phenotype harmonization
(TOPMed T2D Working Group). Runs on Terra/AnVIL. The app is metadata-only —
it never reads subject-level phenotype data.

**Start with [`docs/SPEC.md`](docs/SPEC.md)** — the full, authoritative
specification (inputs, app tabs, generated artifacts, rule library,
acceptance criteria). [`CLAUDE.md`](CLAUDE.md) has the repository map and
build-order summary.

## Setup

Requires R >= 4.1. Install package dependencies:

```r
install.packages(c(
  "xml2", "DBI", "RSQLite", "dplyr", "purrr", "readr", "stringr",
  "glue", "yaml", "testthat", "pkgload", "shiny", "bslib", "DT", "whisker"
))
```

Load the package from a source checkout (no `install.packages()` needed for
local development):

```r
pkgload::load_all(".")
```

Run the full test suite:

```bash
Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat")'
```

Two tests hit the live NCBI mirror and are skipped by default
(`skip_if_offline()` / `skip_on_cran()`); include them with:

```bash
NOT_CRAN=true Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat")'
```

## Milestone docs

Each milestone doc is a runnable walkthrough of that milestone's
functionality, verified against real project data (not illustrative
placeholders):

- [`docs/MILESTONE_1_INGESTION.md`](docs/MILESTONE_1_INGESTION.md) — dbGaP
  `data_dict`/`var_report` XML parsing, the local SQLite catalog, and
  variable search (local / NCBI / GCS fetch paths).
- [`docs/MILESTONE_2_DEFINITIONS.md`](docs/MILESTONE_2_DEFINITIONS.md) — the
  harmonization definition YAML format, its validator, and the CSV<->YAML
  converters.
- [`docs/MILESTONE_3_MAPPING_VALIDATION.md`](docs/MILESTONE_3_MAPPING_VALIDATION.md) —
  the variable mapping CSV parser, the section 4.3 validation suite against
  the catalog + a definition, and blank mapping-CSV templates.
- [`docs/MILESTONE_4_RULE_LIBRARY.md`](docs/MILESTONE_4_RULE_LIBRARY.md) —
  the cleaning rule library (every SPEC 5.3 rule type), the `rules.yaml`
  format/validator, expression safety, and the rule-proposal engine.

## Repository layout

- `R/` — package source (ingestion/catalog, definition format, code
  generation as milestones land).
- `inst/examples/ARIC/` — reference project mapping CSVs.
- `inst/harmonizations/` — the reference harmonization target (CSV source +
  converted YAML).
- `inst/harmonizations/categories/` — the bundled **category library**: one
  category-level definition per file, named
  `variable_category_<category_name>.yaml` (SPEC section 2.3, decisions
  D8–D15). Categories compose into study definitions in the Project tab
  (the core `dbGAP_variables` category is always included); the Target
  editor saves are kind-aware — a category definition downloads as
  `variable_category_{category_name}.yaml`, a study definition as
  `{name}_v{version}.yaml` with its `sources:` provenance. Per-category
  exam-mapping CSVs follow the `..._exam<N>_<category>.csv` naming
  convention and compose into one study mapping per exam; the Gap filler
  tab builds them from the catalog.
- `inst/templates/` — Rmd generation templates (later milestones).
- `docs/` — specification and milestone walkthroughs.
- `data-raw/` — one-off authoring scripts that produce files shipped in
  `inst/` (not part of the package API).
- `reference/` — legacy Jupyter notebooks this app replaces (for
  understanding the workflow being generated; not reused verbatim).
- `tests/testthat/` — unit tests, run after every milestone.
