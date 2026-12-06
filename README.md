# hsgen — dbGaP Phenotype Harmonization Script Generator

R Shiny app (and supporting `hsgen` package) that generates data extraction
and data cleaning R Markdown scripts for dbGaP phenotype harmonization
(TOPMed T2D Working Group). Runs on Terra/AnVIL. The app is metadata-only —
it never reads subject-level phenotype data.

**Start with [`docs/SPEC.md`](docs/SPEC.md)** — the full, authoritative
specification (inputs, app tabs, generated artifacts, rule library,
acceptance criteria). [`CLAUDE.md`](CLAUDE.md) has the repository map and
build-order summary.

The generated extraction script can obtain the trait data two ways (set
`trait_source.method` in the project config, or pick it per run on the Generate
tab): from **dbGaP consent-group files** (default) or from the **PIC-SURE API**
via the [`picsure` R adapter](https://github.com/hms-dbmi/pic-sure-r-adapter-hpds).
Only extraction differs; the cleaning script is shared. The app itself does not
need `picsure` — only the generated PIC-SURE scripts do. See SPEC section 4.4
and [`docs/MILESTONE_13_PICSURE.md`](docs/MILESTONE_13_PICSURE.md).

## Setup

Requires R >= 4.1. `hsgen` is not on CRAN, so **its dependencies must be
installed first**; `install.packages(<folder>, repos = NULL, type = "source")`
does not fetch them and fails with `ERROR: dependency 'zip' is not available
for package 'hsgen'` (or the same for any other missing package).

### 1. Install the dependencies

The list matches `Imports:` in [`DESCRIPTION`](DESCRIPTION) (`tools` ships
with R). `testthat`, `knitr` and `rmarkdown` are needed only for the tests
and vignettes; `pkgload` only for running from a source checkout.

```r
install.packages(c(
  "xml2", "DBI", "RSQLite", "dplyr", "purrr", "readr", "stringr",
  "glue", "yaml", "whisker", "shiny", "bslib", "DT", "zip",
  "testthat", "knitr", "rmarkdown", "pkgload"
))
```

Alternatively, let R work out the dependencies from `DESCRIPTION` (this
needs the `remotes` package):

```r
install.packages("remotes")
remotes::install_deps("harmonization-script-generator", dependencies = TRUE)
```

### 2. Install or load `hsgen`

Install it into your R library (run from the folder that *contains* the
checkout, or give the full path):

```r
install.packages("harmonization-script-generator", repos = NULL, type = "source")
library(hsgen)
hsgen::run_app()
```

Or, for development, load the package from a source checkout without
installing it:

```r
pkgload::load_all(".")
```

On Terra/AnVIL (RStudio or a Jupyter R kernel) the same steps apply:
upload or `git clone` the repository into the workspace, install the
dependencies in step 1 once per cloud environment, then install or load
`hsgen` as above. Packages go into your user library
(e.g. `~/R/x86_64-pc-linux-gnu-library/`), which is lost when the cloud
environment is deleted, so repeat step 1 after recreating it.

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
