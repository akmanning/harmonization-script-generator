# Project Specification: dbGaP Phenotype Harmonization Script Generator (Shiny)

**Prepared for:** Claude Code
**Author:** Alisa Manning (amanning@broadinstitute.org), TOPMed T2D Working Group
**Date:** August 18, 2026

---

## 1. Goal

Build an R **Shiny app** that generates **R Markdown scripts** for extracting and cleaning
dbGaP phenotype data for the TOPMed Prediabetes/T2D trait harmonization project. The app
replaces two hand-maintained Jupyter notebooks (`ARIC_E4_dbGaP_variable_extraction_AMB_APR25.ipynb`,
`ARIC_Data_cleaning_AMB_MAY25.ipynb`) whose per-exam, per-dataset code was written by
copy-paste and suffered truncated cells, inconsistent variable naming, and a manually
built output data dictionary.

The app is **metadata-only**: it reads variable mapping CSVs and dbGaP data dictionary
XMLs, validates them, and emits parameterized `.Rmd` scripts. It never touches
subject-level phenotype data. The generated `.Rmd` scripts run on **Terra/AnVIL**
(R kernel, `gsutil` available and authenticated) and do all data access there. The app
itself also runs in a Terra workspace (Shiny via RStudio or `shiny::runApp` in the
workspace environment).

**Cohort-generic, ARIC-first.** Nothing cohort-specific may be hard-coded. ARIC
(phs000280.v9.p3, exams 1-7) is the reference implementation and acceptance test.
The design must accommodate FHS (multi-phase: Original/Offspring/Gen3), MESA, WHI, CHS.

**Harmonization-generic.** The harmonization target (the trait list and its rules) is
a pluggable, user-authored document (section 2.3). Users must be able to create a new
harmonization definition in the app — or import one from CSV — and generate scripts
against it without touching app code. The TOPMed Prediabetes spec v1.7 is one such
document, shipped as the reference example.

---

## 2. Inputs

### 2.1 Variable mapping CSVs (one per cohort exam) — the core driver

Format (already in production; see `ARIC_Exam_[1-7]_dbGaP_variables_revised_AUG2026.csv`),
UTF-8, one row per variable:

| column | meaning |
|---|---|
| `accession` | study accession, e.g. `phs000280.v9.p3` |
| `cohort_label` | e.g. `ARIC` |
| `dataset_accession` | e.g. `pht012813.v2.p3` |
| `dataset_name` | e.g. `DERIVE48` |
| `dataset_description` | human label |
| `variable_accession` | e.g. `phv00511976.v2.p3` |
| `variable_name` | dbGaP VARNAME, e.g. `FAST0841` |
| `variable_description` | from the data dictionary |
| `useTF` | TRUE/FALSE |
| `needs_derived` | N = direct copy; Y = recode/convert/derive; M = merge key |
| `final_variable_name` | harmonized name, e.g. `Fast_E4` (`_EX` suffix pattern with X = exam number) |
| `final_data_type` | categorical / continuous / character / string |
| `source_type` | controlled vocabulary: `dbgap_variable`, `derived`, `constant`, `not_available`, `merge_key`, `helper` |
| `note` | recode instructions, unit conversions, caveats, alternatives |
| `category` | *optional* (D14): the harmonization category this row belongs to (a `category_name` from the active definition, section 2.3) |

**Category mapping slices (D14, milestone 10).** The `category` column is optional:
legacy 14-column files parse with an `info` finding (never an error) as
*uncategorized*. A file's category is the column's single unique non-blank value;
when the column is absent it is inferred from the `..._exam<N>_<category>.csv`
filename convention (e.g. `ministudy_exam4_Glycemic_variables.csv`; the exam number
must follow `exam` with no separator, so legacy `ARIC_Exam_4_...` names never
match). An explicit column wins over the filename. Several files may be uploaded
per exam — one per category — and they compose into one study mapping per exam:
downstream consumers (review, rules, generation, coverage) always see the composed
frame. Rows for the core `dbGAP_variables` category are auto-generated from the
project configuration (D15) and prepended to every composed mapping; a
user-supplied CSV claiming that category is rejected.

Semantics the generator must honor:
- `dbgap_variable` -> pull this column from the dataset file, rename to `final_variable_name`.
- `helper` -> pull the column but do NOT rename to a final variable; it feeds a derived variable (its `note` says which).
- `derived` -> no dbGaP pull; the cleaning script creates it (rule library, section 5.3).
- `constant` -> the cleaning script assigns a fixed value (value given in `note`).
- `not_available` -> the cleaning script creates the column filled with the missing code (`-9` for categorical, `NA` for continuous).
- `merge_key` -> the dataset's SUBJECT_ID column; used for joins, never output as a final column.

### 2.2 dbGaP metadata bundle: data dictionaries + variable reports — INGESTED FIRST

The full set of dbGaP metadata files for a study accession is available to the app:
one `*.data_dict.xml` **and** one `*.var_report.xml` per dataset (e.g., ARIC
phs000280.v9.p3 has 415 of each). **Ingesting all files for a phs accession is the
first step of the app workflow** (see Study ingestion tab, section 3). The ingested
catalog powers variable search, validation (section 4.3), and the output data
dictionary (section 5.4).

**data_dict.xml** (standard dbGaP format): per variable — phv id, name, description,
type, unit, coded values. Parse with `xml2` (vendor UW-GAC `dbgaptools` read
functions as reference).

**var_report.xml** (standard dbGaP format): root `<data_table>` carries dataset name,
`dataset_id` (pht.vN), `study_id` (phs.vN), participant_set, date_created. Per
`<variable>` (attributes: `id` = phv.vN.pN, `var_name`, `calculated_type`, `units`,
`reported_type`):
- `<description>`
- `<total><subject_profile><sex>` male/female counts
- `<total><stats><stat>` with `n`, `nulls`, and for continuous variables `mean`,
  `sd`, `median`, `min`, `max` (categorical variants use `*_count` attributes)
- `<enum code="..." count="...">label</enum>` entries — the coded-value frequency
  table with human-readable labels
- `<example count="...">value</example>` entries for continuous variables
- Entries may repeat per consent group (id suffixed `.c1`, `.c2`, ...) in addition
  to the `total` entry; ingest the totals and keep per-consent entries accessible.

**Ingestion output — the study variable catalog:** a persistent local cache
(SQLite via `RSQLite`, or parquet/rds; must survive app restarts and load fast) with
tables for studies, datasets, and variables. Variable rows carry: phv (base +
versioned), name, dataset pht + name, description, type, units, coded values with
labels and counts, n/nulls, summary stats, sex counts, source filenames, and a
precomputed lowercase search field (name + description + dataset + enum labels).
Support multiple phs accessions side by side; re-ingestion replaces a study's rows
idempotently.

### 2.3 Harmonization target definition — PLUGGABLE, USER-AUTHORED

**Core design requirement: the harmonization target is an input document, not a
constant.** The app must make it easy to create, edit, version, and switch between
harmonization definitions (e.g., a future prediabetes spec v1.8, a lipids-focused
harmonization, a different working group's trait list). Nothing downstream — variable
blocks, conditional rules, coverage matrix, output data dictionary, file naming — may
hard-code any particular trait list.

**Harmonization definition file format** (one file per harmonization project;
YAML preferred, CSV import supported):

```yaml
harmonization:
  name: TOPMed_Prediabetes
  version: "1.7"
  date: 2026-01-16
  contacts: [amanning@broadinstitute.org, ...]
  output_file_pattern: "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_Prediabetes.csv"
  visit_placeholder: "_EX"        # suffix pattern; X replaced by exam number
  missing_codes: {categorical: "-9", continuous: NA}
variables:                        # ordered; order = output column order
  - name: Sex
    exam_specific: false
    type: categorical
    coding: {1: male, 2: female}
    description: ...
  - name: FG_EX
    exam_specific: true
    type: continuous
    units: mg/dL
    description: Fasting glucose
    derivation:                   # optional; declares this as a derived target
      rule: conditional_value
      value_from: GLU_EX
      conditions: ["Fast_EX == 1"]
      else: NA
  - name: T2D_treatment_EX
    type: categorical
    coding: {0: none, 1: OHA, 2: insulin, 3: OHA+insulin, 4: unspecified}
  ...
blanking_rules:                   # row-level NA policies
  - when: "T1D_EX == 1 | SDM_EX == 1 | AGE_lt_25_EX == 1 | PRG_EX == 1"
    set_na: [group: t2d_glycemic]   # variable groups declared on variables via tags
```

Requirements:
- Variables carry optional `tags`/groups (e.g., `t2d_glycemic`) so blanking and
  reporting rules reference groups, not hand-listed columns.
- `derivation` entries reference the generic rule library (section 5.3) by rule type +
  named inputs; they contain **no R code**.
- A JSON-schema-style validator for the definition format, with clear error messages.
- **Converters**: import the existing `TOPMed_Prediabetes_data_dictionary_v1.7.csv`
  into this format (ship the converted YAML in `inst/examples/`); export any
  definition back to a flat CSV for sharing with the working group.

**In-app authoring (Target editor tab, section 3):** create a new definition from
scratch, from a copy of an existing one, or from CSV import; add/remove/reorder
variables through a form (name, type, units, coding table, missing convention,
derivation rule picker, tags); edit blanking rules; validate; save with a version
string. Definitions are stored as standalone files so they can be committed to git
and shared.

The v1.7 prediabetes definition is the reference instance and drives the ARIC
acceptance tests, but it is loaded like any other definition.

**Definition schema v2: category-level definitions (milestones 7–9, decisions
D8–D13/D15).** A definition is either *study-level* or *category-level*; the kind
is inferred from which identity key the `harmonization` header carries — never a
separate `kind:` field (D8):

- **Study definition**: `harmonization.name` (everything above; backward
  compatible — all previously saved files keep loading as study definitions).
- **Category definition**: `harmonization.category_name` instead of `name` (e.g.
  `Demographic_variables`), with `label` as its human-readable display name (D9).
  `version`, `date`, `contacts`, `visit_placeholder`, and `missing_codes` are
  valid at both levels; `output_file_pattern` and `sources` are study-level only
  and are rejected on a category file by the validator (D10/D11). Category
  variables may omit `tags`/`derivation`, and a category file may omit
  `blanking_rules`.

The bundled **category library** lives in `inst/harmonizations/categories/`, one
file per category named `variable_category_<category_name>.yaml` (D9). The
shipped library splits the v1.7 study definition into categories
(`dbGAP_variables`, `Demographic_variables`, `Diabetes_status_variables`,
`Glycemic_variables`, `Anthropometry_variables`, `Cardiovascular_variables`,
`Cancer_variables`, `Blood_pressure_variables`, `Medication_variables`,
`Lipid_variables`; assignments reviewed 2026-08-26 —
`data-raw/split_prediabetes_categories.R`).

**Composition** (`compose_definitions()`, milestone 8): category definitions
concatenate into one study definition. Each variable is stamped with a `category`
field from its source's `category_name`; provenance is recorded under
`harmonization.sources:` as `{file, category_name, version}` entries —
informational only: on reload the app uses the study file's own contents (D10).
Conflict policy (D13): a variable name defined in two categories fails with an
actionable error naming both; `missing_codes`/`visit_placeholder` must agree
across inputs; blanking rules are concatenated, with `{group: <tag>}` references
resolved against the union of tags after merge. `decompose_definition()` inverts
a fully categorized study definition back into per-category files (the
category-library edit loop).

**The core category (D15).** `variable_category_dbGAP_variables.yaml` (`Cohort`,
`Cohort_Phase`, `dbGaP_Subject_ID`, `Subject_ID`, `Cohort_ID`) is always part of
every study composition: pre-selected in the Project tab's multi-select and
implicitly prepended by `compose_definitions()` even if omitted. Its mapping
rows are auto-generated, not user-authored — constants from the project
configuration plus `merge_key` rows from the Subject-ID linkage machinery — so
no category mapping CSV exists for it, coverage treats it as always satisfied,
and the Gap Filler never lists its variables as gaps. The file itself remains
editable in the library (it evolves by version), but a study definition can
never exclude it.

**Save semantics (D12).** The active definition's own kind drives Save YAML in
the Target editor: a category definition downloads as
`variable_category_{category_name}.yaml`, a study definition as
`{name}_v{version}.yaml` (a composed study carries its `sources:`). "Save
category as…" downloads one category slice of a fully categorized study
definition as a library-ready file. Exported CSVs append a trailing `category`
column only when at least one variable is categorized, keeping the legacy
9-column layout byte-identical otherwise.

### 2.4 Project configuration (entered in the app, saved as YAML/JSON)

- Cohort label, phase label(s), study accession.
- Metadata source for ingestion: local folder path, GCS bucket/prefix + phs ID, or
  NCBI dbGaP `pheno_variable_summaries` URL (see Study ingestion tab).
- GCS bucket root for dbGaP files, e.g. `gs://fc-secure-.../dbgap/`.
- dbGaP file path template. Observed ARIC pattern:
  `{bucket}/{phs}.{cN}/{phs_base}.{pht}.{cN}.{DATASET}.{CONSENT_TAG}.txt.gz`
  e.g. `phs000280.v8.p2.c1/phs000280.v8.pht012813.v1.p2.c1.DERIVE48.HMB-IRB.txt.gz`.
  The template must be editable per project (other cohorts differ).
- Consent groups: list of `{suffix, tag}` pairs, e.g. `c1/HMB-IRB`, `c2/DS-CVD-IRB`.
- Subject-ID linkage file (e.g. ARIC `pht001440 ... ARIC_Subject.MULTI.txt.gz`,
  columns dbGaP_Subject_ID, SUBJECT_ID, consent, ...).
- Output bucket paths for `raw_data/` and `transformed_data/`.
- Analyst initials and date string for file naming.
- Attendance handling (see Decision D1).
- **Trait data source (D16):** `trait_source.method` is `dbgap_files` (default; a
  config with no block means this) or `picsure`. A `picsure:` block holds the
  PIC-SURE settings (section 4.4): `platform`, `token_env` (the *name* of the
  environment variable carrying the personal access token - the token itself is
  never stored in a config, a script parameter, or a generated file),
  optional `token_file`, `concept_path_template`, and the optional
  `subject_id_concept` / `dbgap_subject_id_concept`. The block is validated only
  when PIC-SURE is the method in force.

---

## 3. Shiny app requirements

Tabs/workflow:

1. **Study ingestion (first step)** — acquire and parse all `*.data_dict.xml` and
   `*.var_report.xml` files for a phs accession into the study variable catalog
   (section 2.2), with a progress bar and a completion summary (datasets found,
   variables indexed, dict/report pairs matched, unpaired files listed as warnings).
   Ingested studies appear in a picker; re-ingest and multi-study support required.
   All other tabs that reference variables draw from this catalog.

   **Three ways to acquire the files (all three required):**

   a. **Fetch from a Google workspace bucket (button).** Inputs: bucket/prefix
      (e.g., `gs://fc-secure-.../dbgap/`) and a phs ID (e.g., `phs000280`). The app
      runs `gsutil ls` filtered to `*{phs}*data_dict.xml` and `*{phs}*var_report.xml`
      under the prefix (searching consent-group subfolders like `phs000280.v9.p3.c1/`),
      shows the matched file count for confirmation, then `gsutil -m cp` them to a
      local staging directory and ingests. Runs on Terra where `gsutil` is present
      and authenticated; surface gsutil errors (auth, no matches) verbatim in the UI.

   b. **Fetch from the NCBI dbGaP public repository (button).** Input: the FTP/HTTPS
      URL of the study's `pheno_variable_summaries` directory, e.g.
      `https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/`.
      Pre-fill the URL from a template
      (`https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/`)
      when the user enters a phs ID, but keep the field editable. The app retrieves
      the directory listing over HTTPS, filters to `*.data_dict.xml` and
      `*.var_report.xml`, shows the count, downloads to the staging directory
      (`curl`/`download.file` with retries and a resumable loop), and ingests. These
      metadata files are public (no subject-level data), so this path needs no
      credentials and also works off-Terra.

   c. **Local folder** — point at a directory already containing the XMLs (the
      original workflow; also the landing spot of (a) and (b), so ingestion code is
      shared).

   The staging directory layout is `{app_data}/studies/{phs}.{v}.{p}/` so fetched
   bundles are versioned, reusable, and re-ingestable without re-downloading.
2. **Project setup** — configuration form (section 2.4); save/load config; select the
   active harmonization definition and active study. The bundled-definitions picker
   is a multi-select over both the study files and the category library
   (section 2.3), labeled by kind: one selection loads directly (study or
   category), several compose into a study definition via `compose_definitions()`
   with the core `dbGAP_variables` category pre-selected and always included
   (D15); composition errors surface as notifications. The status line shows kind
   and categories, e.g. "Active definition: X v1.0 (study; categories:
   dbGAP_variables, Demographic_variables; 9 variables)".
3. **Target editor** — create/edit/import/export harmonization definitions
   (section 2.3): variable list with form-based add/remove/reorder, coding tables,
   derivation rule picker, tags/groups, blanking rules, format validation, versioned
   save. Starting a new harmonization project must take minutes, not code changes.
   The "new definition" flow offers a study/category kind choice (category asks for
   `category_name` + optional `label`, and has no `output_file_pattern`, D11); the
   variable form has a category picker (existing categories or free text); the
   table shows a `category` column once any variable is categorized; saves are
   kind-aware (D12), including "Save category as…" for one slice of a study
   definition.

   **Built-in variable search (required):** a simple search box over the ingested
   catalog — matches variable name, phv, description keywords, dataset name, and
   coded-value labels; filters for dataset and type; results in a compact table.
   Selecting a result opens a **variable detail panel rendered from the var_report**:
   description, phv/pht accessions and versions, type and units, n and nulls, the
   coded-value frequency table with labels (for categoricals), min/max/mean/median/sd
   and example values (for continuous), and male/female counts. From the detail
   panel: copy accession, and one-click actions "use as source for selected target
   variable" (pre-fills a mapping row) and "seed a new target variable from this"
   (pre-fills name/type/units/coding in the definition form). The same search
   component is reused in the Mapping review tab.
4. **Mapping upload & validation** — upload one or more exam mapping CSVs (several
   per exam allowed, one per category, D14 — they compose into one study mapping
   per exam); run the validation suite (section 4.3) **against the active
   harmonization definition and the ingested catalog**; render a pass/fail report
   with row-level messages and an exam × category status list with per-slice
   results. Offer a blank mapping-CSV template generated from the active
   definition (one row per target variable, ready to fill with dbGaP accessions),
   with a per-category picker (the category column pre-filled and the D14
   filename convention applied; the core category is excluded, D15).
5. **Gap filler** (milestone 11) — a dedicated tab for filling a category's
   per-exam mapping gaps from the catalog. Left to right: (a) *Definition &
   scope*: pick the working category — from the active definition's categories or
   a bundled category definition loaded directly — and exam (the core category
   never appears: its rows are auto-generated, D15); (b) *Gap list*: the
   category's definition variables with live per-exam coverage status (study
   mapping + in-progress rows); selecting a gap sets the current target;
   (c) *Catalog search* upgraded to multi-select with a persistent **selection
   basket** kept across queries; (d) *Assignment*: "Use basket as sources" maps
   the basket to the target — one source inserts a `dbgap_variable` row
   (`needs_derived = "N"`), several insert the ARIC multi-source convention (one
   `derived` row with the final-variable metadata plus one `helper` row per
   source), with a note field and source_type override; SUBJECT_ID merge-key rows
   are auto-added for newly used datasets. The tab maintains one in-progress
   mapping CSV per (exam, category) — "Save mapping CSV" downloads it under the
   D14 name, "Adopt into study" registers it as a category slice in the study
   mappings; existing category CSVs load back in.
6. **Mapping review** — table view (DT) grouped by dataset accession, mirroring the
   Excel-filtered screenshots embedded in the old notebooks; filterable by
   `source_type`, exam, dataset; shows which target variables are covered, missing,
   or `not_available`; the "fill gaps from the catalog" card points at the Gap
   filler tab.
7. **Rule editor** — view/edit cleaning rules (section 5.3) attached to each mapping
   row; rules are data (YAML), not free-form code; live preview of the R code a rule
   will generate. Rule proposals use var_report coded values/labels (e.g., seeing
   codes {0, 1, T} auto-proposes `map_values {T: "-9"}`).
8. **Generate scripts** — select exams; emit per exam: extraction `.Rmd`, cleaning
   `.Rmd`, plus one shared `functions.R`. Download as zip and/or write directly to a
   chosen directory; also emit a `README.md` describing the run order. Generation
   consumes the composed per-exam mapping and requires a study-level definition
   (D11). A **Trait data source** radio (default: the project config's method,
   D16) chooses how the extraction script gets the trait data - dbGaP files or
   the PIC-SURE API (section 4.4) - for that run; choosing PIC-SURE without
   valid settings disables generation and lists what is missing.
9. **Coverage report** — matrix of target variables (from the active definition) x
   exams with status (mapped / derived / constant / not available), exportable,
   with category as a grouping/filter dimension (core-category variables never
   report missing, D15); this doubles as the "Harmonizing Information" starting
   point required by the working group.

Implementation notes:
- Plain Shiny + `bslib`, `DT`, `yaml`, `glue`, `xml2`, `readr`, `dplyr`, `purrr`.
- Script generation via text templating (`glue`/`whisker` templates stored in
  `inst/templates/`), NOT string concatenation scattered through server code.
- No runtime dependencies on GitHub or other code-hosting URLs: vendor `dbgaptools`
  read functions rather than `source()`ing from GitHub. The only outbound network
  calls at runtime are the user-initiated fetches in the Study ingestion tab
  (`gsutil` to the workspace bucket; HTTPS to ftp.ncbi.nlm.nih.gov), and both must
  degrade gracefully (clear error, local-folder fallback) when unavailable.

---

## 4. Generated artifact 1: extraction R Markdown (per exam)

Reproduces the logic of the extraction notebook, but generated and correct:

1. Setup chunk: libraries (`dplyr`, `purrr`, `readr`), `source("functions.R")`,
   params block (`params$exam`, bucket paths, date) so the same Rmd is re-runnable.
2. For each unique `dataset_accession` with `source_type` in
   {dbgap_variable, helper, merge_key}:
   - `gsutil cp` each consent-group file; **check `file.exists()` and fail loudly**.
   - `read_tsv(..., comment = "#")` each; `bind_rows_with_coercion()` (put this
     function in `functions.R` once — the notebook pasted it 9 times and two pastes
     were truncated mid-expression, e.g. `bind_rows_with_coercion` assigned without
     being called and `data_li` cut off; the generator makes this class of bug
     impossible).
   - Select `SUBJECT_ID` + the mapped VARNAMEs; **verify every expected VARNAME is
     present in the file's columns and report any that are not**.
   - Rename to `final_variable_name` (helpers keep `VARNAME_derive_<target>` style
     names taken from the mapping `note`).
3. Full join all dataset frames by `Subject_ID`; report `dim()` per input and merged.
4. Merge the dbGaP Subject-ID linkage file -> `dbGaP_Subject_ID`.
5. QC chunk: row counts per consent group, duplicate Subject_ID check, per-column
   missingness table.
6. Write `"{COHORT}_Exam{X}_raw_dataframe_{ANALYST}_{DATE}.csv"` and the combined
   filtered data dictionary CSV; `gsutil cp` both to `{output_bucket}/raw_data/`.

Naming rule: avoid syntactically invalid R names — the old pipeline's `2hrG_E4` became
`X2hrG_E4` on `read.csv` round-trip and required a manual workaround. Enforce
`make.names(final_variable_name) == final_variable_name` at validation time.

### 4.3 Validation suite (run in-app before generation; re-emitted as assertions in the Rmd)

- Every `variable_accession` exists in the ingested study catalog; VARNAME and
  dataset accession match; versions current against the catalog.
- Every mapping row with `source_type == dbgap_variable` has non-empty
  `final_variable_name`, `final_data_type`.
- Every dataset used has a `merge_key` row.
- Every `final_variable_name` resolves to a variable in the active harmonization
  definition (after `_EX` expansion); all definition variables covered per exam
  (any status); list gaps and orphans.
- `final_variable_name` values unique per exam and syntactically valid in R
  (uniqueness is checked on the composed frame, so duplicates across category
  slices are caught).
- Category checks (D14/D15, milestone 10): every mapping `category` exists in the
  active definition; only auto-generated rows may claim the core
  `dbGAP_variables` category (user rows claiming it are an error). For a
  categorized definition, coverage reports per category ("category
  Anthropometry_variables: 0/5 variables mapped (missing: …)") instead of a wall
  of per-variable misses; uncategorized definition variables keep per-variable
  warnings; the core category never reports gaps.
- Warn list: rows whose `note` contains "CAUTION", "verify", or "DO NOT USE"
  (e.g., ARIC `CHOLMDCODE51` whose dbGaP description begins "DO NOT USE"; the
  CHEM2/pht012503 visit-assignment question).

---

### 4.4 PIC-SURE extraction variant (D16)

A second way to obtain the same raw dataframe: instead of copying dbGaP
consent-group files, the extraction script queries the **PIC-SURE API** through
the `picsure` R adapter (<https://github.com/hms-dbmi/pic-sure-r-adapter-hpds>,
a `reticulate` wrapper over the Python adapter). Selected by
`trait_source.method: picsure` or `generate_scripts(trait_source = "picsure")`;
the generator writes `{COHORT}_Exam{X}_extraction_picsure.Rmd` and a shared
`picsure_functions.R` (helpers, unit-tested like `functions.R`) in place of the
dbGaP-file extraction Rmd. **Everything downstream is common**: both variants
write the same `{COHORT}_Exam{X}_raw_dataframe_{ANALYST}_{DATE}.csv` schema
(IDs first, then final names, helper columns as `VARNAME_derive_<target>`), so
one cleaning script, output data dictionary, and README serve both. The app
stays metadata-only and gains no runtime dependency; only the *generated*
script needs the `picsure` package (installed on Terra with
`remotes::install_github("hms-dbmi/pic-sure-r-adapter-hpds@v2.0.0")`).

- **Addressing.** PIC-SURE identifies a variable by a concept path. The path is
  built per mapping row from the project's `concept_path_template` (default
  `\{phs}\{pht_base}\{phv_base}\{VARNAME}\`, placeholders `{phs}`,
  `{pht_base}`, `{phv_base}`, `{VARNAME}`, `{DATASET}`) and the row's
  `variable_accession` / `dataset_accession`; a row without an accession is an
  error finding. The raw data dictionary gains a trailing `CONCEPT_PATH` column.
- **Query shape.** One participant-level, include-only query per dataset
  (`buildQuery(includeConcepts = ...)`, `runQuery(type = "participant")`),
  full-joined on PIC-SURE's participant id, mirroring the per-dataset blocks of
  the file-based script. `SUBJECT_ID` merge-key rows are not requested.
  `drop_all_missing` (default `TRUE`) drops participants with no value for any
  extracted variable so the frame holds the same participants a dbGaP file
  extraction would.
- **Identifiers.** PIC-SURE's participant id is *not* the dbGaP `SUBJECT_ID`.
  `subject_id_concept` / `dbgap_subject_id_concept` name concepts whose values
  populate `Subject_ID` / `dbGaP_Subject_ID`. Without the first, `Subject_ID`
  falls back to the PIC-SURE id with a generation finding and a runtime
  warning; without the second there is no `dbGaP_Subject_ID` column (the dbGaP
  linkage file is not read in this mode) and a generation warning says the
  cleaning script's expected-column check will fail. Participants lacking the
  identifier concept raise a runtime warning.
- **Fail-loud checks.** Every requested concept path must come back as a column;
  otherwise the script stops listing the missing paths with
  `searchDictionary()` suggestions. The QC section prints the distinct values of
  every non-numeric column so a codes-vs-labels mismatch is visible before
  cleaning.
- **Authentication.** The token comes from the environment variable named by
  `picsure_token_env` (then `picsure_token_file`), is passed straight to
  `picsure::connect()`, and is never a `params` entry, so `str(params)` and the
  knitted HTML cannot leak it. Authenticated platforms without a token fail
  with a message naming the variable.

Known unknowns to verify on the first real run (they depend on the live
platform, not on this app): the exact concept-path shape and identifier concepts
of the target PIC-SURE deployment, and whether categorical dbGaP variables are
served as raw codes or decoded labels (the cleaning rules assume raw codes).

## 5. Generated artifact 2: cleaning R Markdown (per exam)

Reproduces the cleaning notebook as a systematic, rule-driven script. Structure:

1. Params + load raw dataframe and raw dd from `raw_data/`.
2. Attendance handling per Decision D1 (default: keep all participants, add
   `Attended_exam_EX` flag; optional config: filter to attendees like the current
   notebook — either way, report counts).
3. **Variable blocks in the order declared by the active harmonization definition.**
   Each block is generated from the mapping row + its cleaning rule and always
   contains: before-table (`table(..., useNA="always")` or `summary()`), the
   transformation, after-table, and an explicit `stopifnot()`/assertion where
   feasible (e.g., all values in the allowed coding set from the definition).
4. Conditional-NA pass: derivation rules from the definition (e.g., FG/RNDGL/INS/
   TwohrG in the prediabetes instance), then the definition's `blanking_rules`
   (derive first, blank last). None of this logic is hard-coded; it is compiled
   from the definition + rule library.
5. `Prior_exam_diabetes_diagnosis` / `_gly` from prior-exam diabetes columns pulled
   as helpers (e.g., ARIC E4 uses `DIABTS03` from DERIVE13 and `DIABTS34` from
   DERIVE37).
6. Final column-set check against the active harmonization definition (the
   notebook's `expected_colnames` check, generated rather than typed), column
   ordering per the definition, `write.csv` using the definition's
   `output_file_pattern`, `gsutil cp` to `transformed_data/`.
7. `sessionInfo()` chunk.

### 5.3 Cleaning rule library (rules as data, not code)

A YAML (or CSV) rule set keyed by `final_variable_name` per exam, with rule types:

- `map_values`: e.g. `{N: "0", Y: "1", U: "-9", T: "-9", " ": "-9"}` + `na_to: "-9"`.
- `map_values` for treatment: `{N: "0", Y: "4"}` (yes -> category 4, meds unspecified).
- `recode_sex`: `{F: "2", M: "1"}`.
- `unit_convert`: factor or expression with a **citable constant**, e.g.
  insulin uIU/mL -> pmol/L `* 6.945` (NOTE: the existing notebook used `* 6`;
  surface this discrepancy as a flagged decision, do not silently pick one),
  TG mg/dL -> mmol/L `/ 88.57`, glucose mmol/L -> mg/dL `* 18.016`.
- `any_of` / `case_when_generic`: derive a categorical from named input columns with
  declared value logic (covers Reported_T2D-style OR-composites without a bespoke rule).
- `flag_with_exclusion_list`: yes/no column + free-text qualifier column with a
  regex exclusion list (covers CA non-melanoma-skin exclusion; seed the list from
  the ARIC E4 notebook); always emit the qualifier frequency table so the analyst
  can extend the list. Cohort-specific lists live in the rule file.
- `conditional_value`: generic "value_from X where <conditions> else NA" (covers
  FG/RNDGL and similar); inputs named in the definition's derivation entry.
- `threshold_flag` (covers AGE_lt_25-style rules), `prior_exam_composite` (covers
  Prior_exam_diabetes_diagnosis), `constant`, `not_available_fill`.

Rule types are **generic and parameterized** — they must contain no
prediabetes-specific column names, so a new harmonization definition can reuse them
without code changes. A definition needing a genuinely new rule type is a small,
isolated addition to the rule library with its own unit test.

Default rules are auto-proposed from the mapping CSV `note` + `final_data_type` +
data-dictionary coded values, then editable in the Rule editor tab. The rule file is
saved alongside the config and versioned with the generated scripts.

### 5.4 Generated artifact 3: output data dictionary

Auto-generate the final data dictionary CSV per exam (the step done "manually in
Excel" today): one row per output column with harmonized name, type, units, coding,
missing convention, source dbGaP accessions (phv/pht), transformation applied
(from the rule), and free-text note. Source it from: the active harmonization
definition + mapping CSV + rule library. Write next to the cleaned data file.

---

## 6. Repository layout Claude Code should create

```
harmonization-script-generator/
  app.R                      # or app/ with ui.R, server.R
  R/                         # ingestion (dd + var_report parsers, catalog/SQLite),
                             # search, validation, templating, rule engine
  inst/templates/            # extraction.Rmd.tmpl, cleaning.Rmd.tmpl, functions.R.tmpl, README.tmpl
  inst/schema/               # JSON schema for harmonization definition + mapping CSV formats
  inst/harmonizations/       # topmed_prediabetes_v1.7.yaml (converted from the v1.7 CSV) + any others
  inst/examples/ARIC/        # the 7 ARIC mapping CSVs + config.yaml + rules.yaml (reference project)
  tests/testthat/            # see section 7
  README.md
```

---

## 7. Acceptance criteria

0. **Ingestion:** point the app at the full ARIC phs000280.v9.p3 metadata folder
   (415 data_dict + 415 var_report XMLs, ~30k variables); ingestion completes with
   progress feedback and a correct summary; the catalog persists and reloads
   instantly on app restart. Search for "waist" returns WSTHPR/ANT* variables across
   visits; the FAST0802 detail panel shows the enum table
   (1=15,046 / 0=519 / T=71, n=15,636) and BMI01 shows mean 27.72, range 14.2-65.91,
   units Kg/(m2) — values taken directly from the var_reports.

0b. **Fetch paths:** the NCBI fetch button, given
   `https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/`,
   lists, downloads, and ingests the study end-to-end with no credentials (this is
   testable in CI). The GCS fetch button is exercised on Terra against a workspace
   bucket: entering the bucket and `phs000280` finds the dict/report XMLs across
   consent-group subfolders, confirms the count, downloads, and ingests. Both land
   in `{app_data}/studies/{phs}.{v}.{p}/` and re-ingest without re-downloading.

1. **Round-trip on ARIC:** with `inst/examples/ARIC/` (mapping CSVs
   `ARIC_Exam_[1-7]_dbGaP_variables_revised_AUG2026.csv`, ARIC config, ARIC rules),
   the app generates 7 extraction + 7 cleaning Rmds that knit on Terra without edits.
2. **E4 golden test:** generated E4 scripts reproduce the existing notebook outputs
   (`ARIC_Exam4_raw_dataframe_AMB_MAY25.csv` schema;
   `ARIC_Exam_4_cleaned_dataframe_JUL25.csv` column set and codings), modulo the
   documented corrections (v9.p3 accessions; `TwohrG_E4` naming; insulin factor
   decision D2; keep-all-participants decision D1).
3. **Validation suite** catches, at minimum: a phv absent from the dictionaries, a
   VARNAME/pht mismatch, a stale version suffix, a missing merge key, a duplicate or
   invalid final name, an uncovered target variable.
4. **Unit tests** for: mapping CSV parser (incl. Windows-1252 input with a warning),
   harmonization definition parser/validator, CSV<->YAML definition converters,
   each rule type's code generation, dd XML parsing, path template expansion,
   coverage matrix.
5. **Flexibility test:** author a small second harmonization definition in the Target
   editor (e.g., 6 variables: IDs, Sex, Age_EX, SBP_EX, HT_med_EX, plus one derived
   variable and one blanking rule), map it against one ARIC exam, and generate
   working scripts — with zero changes to app code or templates.
6. Every generated script is self-contained: params at top, `functions.R` sourced,
   assertions inline, `sessionInfo()` at bottom; no absolute paths outside params.
7. No subject-level data is read by the app itself.
8. **Category composition (milestones 7–8):** both reference category files load
   verbatim as category definitions; composing the whole bundled category library
   reproduces the v1.7 study definition's 41-variable set and both blanking
   rules; compose → write → read → decompose returns each category's variables
   exactly as authored.
9. **Category mapping slices (milestone 10):** two category mapping CSVs for one
   exam compose into a single study mapping with the auto-generated core rows
   prepended; the per-category coverage summary reads "category X: n/m variables
   mapped"; a user CSV claiming the core category is rejected. **Backward
   compatibility:** the 7 legacy ARIC exam CSVs (no category column) still
   validate and generate byte-identical scripts through the unchanged
   single-definition workflow.
10. **Gap Filler end-to-end (milestones 11–12):** ingest the ministudy → compose
    two bundled category definitions via the multi-select (core auto-included) →
    the saved study YAML's `sources:` lists all three categories → upload two
    category mapping CSVs for one exam → gap-fill one variable from the catalog
    basket and adopt it → generation is enabled, and the generated output data
    dictionary carries the core variables (`Cohort`, `dbGaP_Subject_ID`,
    `Subject_ID`, …).

11. **PIC-SURE trait source (D16):** with `trait_source = "picsure"` the generator
    writes `..._extraction_picsure.Rmd` + `picsure_functions.R`; run against a
    mock `picsure` namespace the script produces a raw dataframe with the same
    schema as the dbGaP-file extraction, the shared cleaning script consumes it
    unchanged, a missing concept path stops the script with suggestions, and the
    token appears in no generated file. The default (`dbgap_files`) output is
    byte-identical to what it was before D16.

---

## 8. Known decisions & flags (surface these in the app UI, do not bury)

- **D1 Attendance:** harmonization doc says keep every participant and flag
  exclusions; the current cleaning notebook filters to `Attended_exam == 1`.
  Default = keep all; config toggle to filter. Always report N.
- **D2 Insulin conversion:** notebook used x6 (rounded); standard is x6.945
  (cite: PMC6501531 / NIDDK). Default 6.945, editable, recorded in the output dd.
- **D3 ARIC CHEM2 (pht012503) visit assignment:** mapped to Exam 7 HbA1c; dataset
  n=3,158 is consistent with V7 attendance, but verify against the data on first run
  (generated Rmd should print the check).
- **D4 ARIC `CHOLMDCODE51`:** dbGaP description begins "DO NOT USE" — the Exam 5
  Lipid_med mapping needs investigation before production use.
- **D5 Cumulative vs at-exam self-report:** ARIC Exams 5-7 use `INCSELFREPDM*`
  (self-report DM *by* a date) for `Reported_T2D_EX`; document the caveat in the
  output dd and Harmonizing Information report.
- **D6 Unit inference:** several ARIC dbGaP variables lack units; the notebooks
  inferred them from distributions. Generated cleaning Rmds must print
  `summary()` + a range-plausibility check (e.g., glucose mg/dL typically 35-650)
  before any conversion, and the rule file records the assumed unit.
- **D7 ARIC longitudinal lab alternative:** `V1_V7_Longitudinal_Lab_Data`
  (pht016351.v1.p3) provides Visit, FAST08/FASTING_TIME, glucose (both units),
  HbA1c, lipids (both units) in long format for all 7 visits — a future single-source
  option for the glycemic/lipid block. Out of scope for v1, but do not design the
  mapping schema in a way that precludes a long-format source later.
- **D8 Definition kind by header key:** a definition carries exactly one of
  `harmonization.name` (study) or `harmonization.category_name` (category); the
  key determines the kind — no separate `kind:` field. Backward compatible with
  every previously saved file.
- **D9 Category identity:** `category_name` is the identity, `label` the display
  name; category files share the study header fields except the study-only ones;
  composed variables gain a `category` field; library filenames are
  `variable_category_<category_name>.yaml` under `inst/harmonizations/categories/`.
- **D10 Study provenance:** composed study definitions record their inputs under
  `harmonization.sources:` (`{file, category_name, version}`); informational only.
- **D11 `output_file_pattern` scope:** study-level only; the validator rejects it
  on category files; composition supplies the study default; generation asserts a
  study-level definition.
- **D12 Save semantics:** the active definition's kind drives Save YAML — category
  → `variable_category_{category_name}.yaml`, study → `{name}_v{version}.yaml`.
- **D13 Composition conflicts:** duplicate variable names across categories error
  (no silent last-wins); `missing_codes`/`visit_placeholder` must agree; blanking
  rules concatenate with `{group: <tag>}` resolved against the merged tag union.
- **D14 Category mapping CSVs:** optional `category` column appended to the
  mapping schema (legacy 14-column files parse with an `info` finding); filename
  convention `..._exam<N>_<category>.csv` when the column is absent (explicit
  column wins); per-exam category slices compose into one study mapping.
- **D15 Core category (decided 2026-08-26):** `dbGAP_variables` is always included
  in every study composition; its mapping rows are auto-generated from the
  project configuration and the Subject-ID linkage machinery (source types
  `merge_key`/`constant`); coverage treats it as satisfied; user-supplied CSVs
  claiming it are rejected; the category file itself stays editable in the
  library.

- **D16 Trait-data source (decided 2026-12-06):** trait data can be obtained from
  dbGaP consent-group files (default) or the PIC-SURE API via the `picsure` R
  adapter; the choice is a project-config field (`trait_source.method`)
  overridable per generation run. Only the extraction script differs - the raw
  dataframe schema, cleaning script, and data dictionaries are shared.
  Per-participant identity in PIC-SURE needs explicit identifier concepts
  (never silently equated to the dbGaP `SUBJECT_ID`), and the access token is
  read from the environment at run time and never persisted.

- **D17 Decision registry (decided 2026-12-10):** mapping decisions ("dataset X,
  variable Y is the source of final variable Z") can be shared through a
  git-hosted registry of CSV files, one per dataset at
  `decisions/<phs>/<pht>.csv` (unversioned ids, so decisions survive dbGaP
  version bumps). Rows are the mapping schema (`MAPPING_CSV_COLUMNS`) plus
  `decision_id`, `harmonization`, `definition_version`, `status`
  (`proposed`/`approved`/`superseded`), `decided_by`, `decided_on`,
  `rationale`. `get_decision()` fetches one row by dataset plus variable
  name/phv/final name (approved only by default; ambiguity is an error) from a
  GitHub `owner/repo`, base URL or local clone, at a pinned `ref`;
  `register_decision()` writes to a local clone (review is a normal git PR) and
  `validate_decision_registry()` is the registry repo's CI check. The registry
  location is the `hsgen.decision_registry` option, never hard-coded; a private
  repo's token is read from `GITHUB_PAT` and never persisted. A final variable
  can have several source rows, so a decision is keyed by source variable AND
  final variable.

---

## 9. Out of scope (v1)

- Running the generated Rmds from inside the app.
- Reading or previewing subject-level phenotype data in the app.
- The later analysis stage (T2D/prediabetes case definitions across exams,
  GWAS-ready files) — the generated cleaned per-exam files are the deliverable.
- Non-dbGaP data sources (cohort-direct files), except as free-text notes carried
  into the coverage report.

### Planned future work

- **Other cloud environments.** v1 supports Google Cloud Storage via `gsutil`
  (the Terra/AnVIL target) plus local files. Storage access is already
  concentrated in `gcs_list_files()` / `gcs_fetch_and_ingest()` (metadata
  ingestion) and `acquire_file()` / `deliver_output()` in
  `inst/templates/functions.R` (generated scripts), all keyed on a relative
  path. Extend to other platforms (e.g. S3 for AWS-based workspaces, Azure Blob
  Storage, DNAnexus) by adding `data_mode` values and matching ingestion
  fetchers behind one internal list / copy-in / copy-out interface, validating
  each root's URL scheme against the chosen mode, and updating the generated
  README and the Project / Ingest tabs. Test each backend the way `"local"`
  mode is tested today. See the "Future work: other cloud environments"
  section of `vignettes/00-getting-started.Rmd`.
