# Project plan: Category-level definitions + Catalog Gap Filler

Two improvements to the Harmonization Script Generator, planned as milestones 7–12
(continuing the numbering from CLAUDE.md / SPEC.md milestones 1–6).

- **Improvement 1 (milestones 7–10):** category-level harmonization definitions that
  compose into study-level definitions, with category tracking flowing through the
  Target Editor, saved files, and category-specific exam-mapping CSVs.
- **Improvement 2 (milestone 11):** a dedicated, prominent "Fill gaps from the
  catalog" tab with interactive multi-variable selection and per-category mapping
  file save/load.
- **Milestone 12:** integration, end-to-end tests, SPEC updates.

---

## Design decisions (proposed; confirm before milestone 7)

These parallel the D1–D7 decisions in SPEC.md. D8–D11 are grounded in the two
reference category files provided 2026-08-26
(`ARIC_test/variable_category_demographic_variables.yaml`,
`ARIC_test/variable_category_dbGAP_variables.yaml`).

- **D8 — Definition kind is inferred from the header key.** A category definition
  carries `harmonization.category_name` (e.g. `Demographic_variables`,
  `dbGAP_variables`) *instead of* `harmonization.name`; a study definition carries
  `harmonization.name` as today. Exactly one of the two must be present, and its
  identity determines the kind — no separate `kind:` field. This is backward
  compatible: the existing bundled `topmed_prediabetes_v1.7.yaml` and all
  previously saved files (which have `name`) keep loading as study definitions.
- **D9 — Category identity and shared header fields.** `category_name` is the
  category's identity; `label` is its human-readable display name (e.g.
  `Demographics`). Category files also carry `version` (plain string, e.g. `'1'`),
  `date`, `contacts`, `visit_placeholder`, and `missing_codes` — same as study
  files. When category definitions are composed into a study definition, each
  variable gains a `category` field set to the source's `category_name`. Category
  is distinct from the existing `tags` mechanism (which stays as-is for
  blanking-rule targeting). Filename convention for the library:
  `variable_category_<category_name>.yaml`.
- **D10 — Study-definition provenance.** A study definition records the bundled
  definitions that were loaded to build it under `harmonization.sources:` — a list
  of `{file, category_name, version}` entries. Provenance is informational: on
  reload, the app uses the study file's own contents, not the sources.
- **D11 — `output_file_pattern` scope.** `output_file_pattern` is valid only on
  study-level definitions; the validator rejects it on category files (the two
  reference category files omit it). Composition supplies the study-level default
  `'{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}'` unless the user edits it.
  `label` remains valid at both levels (category label vs study label).
- **D12 — Save semantics.** In the Target Editor, if exactly one bundled category
  definition was loaded (and nothing merged in), Save YAML produces a category
  file (preserving its `category_name`); if multiple were loaded, Save produces a
  study file with `name` + `sources:`. The save/download mechanics
  (`write_definition()`) are unchanged; category downloads are named
  `variable_category_{category_name}.yaml` per D9, study downloads keep
  `{name}_v{version}.yaml`.
- **D13 — Composition conflict policy.** When two category definitions define the
  same variable `name`, composition fails validation with an actionable error
  listing the colliding names and their categories (no silent last-wins).
  `missing_codes` and `visit_placeholder` must agree across composed categories or
  composition errors. Blanking rules are concatenated; `{group: <tag>}` references
  resolve against the union of tags after merge.
- **D14 — Category-specific mapping CSVs.** Mapping CSVs gain an optional
  `category` column (appended to `MAPPING_CSV_COLUMNS`, keeping the legacy 14-column
  files parseable with an `info` finding, not an error). The category is also
  inferred from the filename when the column is absent, using the template
  `..._exam{N}_{category}.csv`; explicit column wins. `state$mappings` becomes
  keyed by exam, with each exam holding one or more category slices that are
  composed into the study mapping for validation and generation.
- **D15 — `dbGAP_variables` is the core category (decided 2026-08-26).** The
  merge-key/linkage machinery is identical for every study, and its variables
  (`Cohort`, `Cohort_Phase`, `dbGaP_Subject_ID`, `Subject_ID`, `Cohort_ID`) must
  always appear in the output files. Therefore:
  - The `variable_category_dbGAP_variables.yaml` category is **always included**
    in every study-level composition — pre-selected and locked in the bundled
    multi-select, implicitly prepended by `compose_definitions()` even if
    omitted, and recorded in `sources:` like any other category.
  - Its mapping rows are **auto-generated, not user-authored**: they come from
    the project config (cohort label, accession, phase) and the Subject-ID
    linkage file machinery (source types `merge_key` / `constant`), so no
    category mapping CSV is required for it, and the Gap Filler never lists its
    variables as gaps.
  - Coverage and validation treat the core category as satisfied by the
    auto-generated rows; a user-supplied mapping CSV claiming the
    `dbGAP_variables` category is rejected with an explanatory error.
  - The core category file itself remains editable in the library like any other
    (it will evolve by version), but a study definition can never exclude it.

---

## Milestone 7 — Definition schema v2: category files, `sources`

Scope: pure data-layer changes; no UI.

- `R/definition_schema.R`:
  - `validate_definition()` accepts either `harmonization.name` (study) or
    `harmonization.category_name` (category), exactly one (D8); a
    `definition_kind(def)` helper returns `"study"` / `"category"`.
  - Enforce D11: error if a category file sets `output_file_pattern`. `label`,
    `visit_placeholder`, `missing_codes`, `contacts`, `date` stay valid at both
    levels.
  - Accept `sources` (study-only) and an optional per-variable `category` string.
  - Relax anything that assumes study-only content: category variables may omit
    `tags`/`derivation` entirely (already true today), and a category file may
    omit `blanking_rules`.
- `R/definition_yaml.R`: `read_definition()` / `write_definition()` round-trip the
  new fields; both reference category files must load unmodified.
- `R/definition_csv.R`: `import_definition_csv()` gains a `category_name` arg
  (producing a category definition); `export_definition_csv()` adds a `category`
  column (still lossy for tags/derivation/blanking, as today).
- Bundled content, under `inst/harmonizations/categories/` with filenames
  `variable_category_<category_name>.yaml` (D9):
  - Adopt the two reference files as seed library entries:
    `variable_category_Demographic_variables.yaml` and
    `variable_category_dbGAP_variables.yaml`.
  - Split the remainder of `topmed_prediabetes_v1.7.yaml` into category files
    (e.g. glycemic, anthropometry, medications) via a new
    `data-raw/split_prediabetes_categories.R` script — variable-to-category
    assignments flagged for the user's review. Keep the original study-level
    YAML in place so existing tests and workflows are untouched.
- Tests: extend `test-definition_schema.R`, `test-definition_yaml.R`,
  `test-definition_csv.R` — kind inference from `name` vs `category_name`,
  both-or-neither rejection, D11 rejection, round-trip of `sources` and
  per-variable `category`; fixture tests that load the two reference category
  files verbatim.

**Demo:** `read_definition()` validates both reference category files as-is; the
v1.7 study file still loads as a study definition.

## Milestone 8 — Composition engine (category → study)

Scope: pure functions in a new `R/definition_compose.R`; no UI.

- `compose_definitions(defs, name, version, ...)` → one study definition:
  - Stamps each variable's `category` from its source's `category_name`.
  - Builds `harmonization.sources` from each input's `{file, category_name, version}`.
  - Applies D13 conflict policy (name collisions, `missing_codes` /
    `visit_placeholder` agreement, blanking-rule concatenation).
  - Supplies study-level defaults for `output_file_pattern` / `label`.
  - Implicitly prepends the core `dbGAP_variables` category (D15) when it is not
    among the inputs, resolving it from the bundled library; a
    `is_core_category(def)` helper centralizes the identification.
- `decompose_definition(def)` (inverse helper): split a study definition back into
  per-category definitions — needed for "edit a category inside a loaded study"
  and for saving a single-category subset.
- `definition_categories(def)` helper: ordered unique categories present.
- Tests: new `test-definition_compose.R` — 2- and 3-category composition, collision
  error message content, blanking-rule merge, round-trip compose → write → read →
  decompose.

**Demo:** composing the split prediabetes category files reproduces the variable
set of the original v1.7 study definition.

## Milestone 9 — UI: multi-select load, category column, category authoring

Scope: `R/mod_project.R`, `R/mod_target_editor.R`, `R/app.R` state.

- **Project tab, "Active harmonization definition" block:**
  - `selectInput("bundled_definition", multiple = TRUE)` (or a checkbox group),
    listing both `inst/harmonizations/` study files and
    `inst/harmonizations/categories/` category files, labeled with kind and
    `label`/`category_name`. The core `dbGAP_variables` category is shown
    pre-selected and locked (D15) — it cannot be deselected when composing a
    study definition.
  - "Load bundled definition" loads one file directly (unchanged behavior) or,
    with multiple selected, runs `compose_definitions()` and sets the result as
    the active definition. Composition errors surface via `notify_errors()`.
  - New state: `state$definition_sources` (list of `{file, category_name,
    version}` for the load), kept in sync so saves can embed provenance.
  - Status line shows kind and categories: "Active definition: X v1.0 (study;
    categories: Demographic_variables, dbGAP_variables; 9 variables)".
- **Target Editor:**
  - DT gains a `category` column, shown whenever the active definition has ≥1
    categorized variable (always populated for composed definitions).
  - Variable form gains a `var_category` select (existing categories + free text)
    so users can create and modify category definitions in the UI.
  - "New definition" flow gains a kind choice (category vs study); choosing
    category asks for the `category_name` (and optional `label`) and blocks
    `output_file_pattern` editing.
  - Save YAML implements D12 (single bundled category loaded → category-level
    file named `variable_category_{category_name}.yaml`; composed →
    study-level file with `name` + `sources:`). Export CSV includes the
    category column.
  - New "Save category as…" download: pick one category from the active study
    definition and download just that slice as a category file (via
    `decompose_definition()`), enabling the category-library edit loop:
    load → modify → save back as a new category version.
- Tests: extend `test-mod_project.R` (multi-select load, sources tracking,
  composition-failure notification) and `test-mod_target_editor.R` (category
  column, kind-aware save, category slice download).

**Demo:** select glycemic + anthropometry bundled definitions, load, see the
category column in the Target Editor, save a study-level YAML whose header lists
both sources with versions.

## Milestone 10 — Category-specific exam-mapping CSVs

Scope: `R/mapping_parse.R`, `R/mapping_validate.R`, `R/mapping_template.R`,
`R/mod_mapping_upload.R`, `R/mod_mapping_review.R`, `R/app.R`, generation glue.

- **Parser:** add optional `category` column (D14); `infer_category_from_filename()`
  alongside the existing exam inference; legacy files parse with `category = NA`
  and an `info` finding.
- **State:** `state$mappings` reshaped to per-exam entries holding a named list of
  category slices (`legacy`/`NA` counts as one slice covering all categories).
  `state_revalidate_mappings()` composes each exam's slices into one study mapping
  before validating.
- **Validation:** new checks — `check_category_known` (mapping category exists in
  the active definition), `check_category_coverage` (per-category coverage of the
  definition slice, so a missing anthropometry CSV reads as "category
  anthropometry: 0/6 variables mapped" rather than a wall of misses), and a
  duplicate-final-name check across composed slices.
- **Core category rows (D15):** a `core_mapping_rows(config, exam)` generator
  emits the `dbGAP_variables` rows automatically from the project config and the
  Subject-ID linkage machinery (source types `merge_key` / `constant`); these are
  prepended to every exam's composed mapping. Coverage treats the core category
  as always satisfied; `check_category_known` rejects a user-uploaded CSV that
  claims the `dbGAP_variables` category.
- **Templates:** `generate_blank_mapping_template(definition, exam, category = NULL)`
  emits a per-category template with the category column pre-filled; the upload
  tab offers a category picker for template downloads.
- **Upload tab:** multiple files per exam allowed (one per category); the mappings
  table shows exam × category with per-slice validation status.
- **Generation:** `generate_scripts()` consumes the composed per-exam mapping —
  no change to the emitted Rmds' structure; the extraction/cleaning models see one
  mapping frame per exam as today.
- **Coverage tab:** add category as a grouping/filter dimension.
- Tests: extend `test-mapping_parse.R`, `test-mapping_validate.R`,
  `test-mapping_template.R`, `test-mod_mapping_upload.R`; regression: the 7
  ARIC exam CSVs (no category column) must still validate and generate
  byte-identical scripts (guard with the existing acceptance fixtures).

**Demo:** upload `aric_exam4_glycemic.csv` + `aric_exam4_anthropometry.csv`,
see them compose into exam 4's mapping and pass validation against a composed
study definition.

## Milestone 11 — Catalog Gap Filler tab (Improvement 2)

Scope: new `R/mod_gap_filler.R` + nav panel (between "4. Mapping upload" and
"5. Mapping review"); extensions to `R/mod_variable_search.R`; the existing
"Fill gaps from the catalog" card on Mapping review becomes a link to the new tab.

- **Workflow panes (left → right):**
  1. *Definition & scope*: pick the working category (from the active definition's
     categories, or load a bundled category definition directly here) and exam.
     The core `dbGAP_variables` category is excluded from the picker — its rows
     are auto-generated (D15), so it never has gaps to fill.
  2. *Gap list*: DT of the category's definition variables with per-exam mapping
     status (mapped / unmapped / partially derived), driven by the same
     `definition_names_for_exam()` + coverage logic as Mapping review. Selecting a
     gap sets the "current target".
  3. *Catalog search*: embedded `mod_variable_search` upgraded to
     `selection = "multiple"` with a persistent **selection basket** — search
     across queries, add results to the basket, review the basket's detail cards.
  4. *Assignment*: "Map basket to target" writes rows into the working
     category-mapping CSV: one selected variable → a `dbgap_variable` row
     (`needs_derived = "N"`); multiple selected variables → one row per source
     with `needs_derived = "Y"` plus the final-variable metadata, mirroring the
     multi-source derivation convention already used in the ARIC CSVs. A note
     field and source_type override are offered, as in the current insert modal.
- **Working files:** the tab maintains one in-progress mapping CSV per (exam,
  category) in the session working dir (same mechanism as `mod_mapping_upload`
  — the file on disk stays the source of truth). Buttons: "Save mapping CSV"
  (download, named `..._exam{N}_{category}.csv` per D14) and "Adopt into study"
  (registers the slice into `state$mappings` so Mapping review / Generate see it).
  Existing category mapping files can be loaded here too, so multiple category
  files can be open across exams simultaneously (they live in `state$mappings`
  like uploads).
- **Search module changes** (shared, so Target editor / Mapping review benefit):
  multi-row DT selection, a basket reactive with add/remove, and a new
  `use_many_as_sources` event alongside the existing `use_as_source` /
  `seed_target`.
- Tests: new `test-mod_gap_filler.R` (testServer: gap computation, basket
  add/remove, single- and multi-source row insertion, save/adopt);
  extend `test-mod_variable_search.R` for multi-select.

**Demo:** load the glycemic category definition, pick exam 4, select two insulin
variables from the ministudy catalog, map them to one derived target, save
`ministudy_exam4_glycemic.csv`, and see it appear in Mapping review.

## Milestone 12 — Integration, e2e, documentation

- **SPEC.md updates:** section 2.3 (definition schema v2: kind/category/sources,
  D8–D14 recorded as decisions), section 2.1 (mapping CSV category column and
  filename convention), new sections for the Gap Filler tab and the category
  library workflow; acceptance criteria additions.
- **e2e (`test-app_e2e.R`):** add a second scenario — ingest ministudy → load two
  bundled category definitions via the multi-select (core `dbGAP_variables`
  auto-included) → compose → download study YAML and assert `sources:` lists all
  three categories → upload two category mapping CSVs for one exam → gap-fill one
  variable → assert `can_generate`, generate, and assert the core variables
  (`Cohort`, `dbGaP_Subject_ID`, `Subject_ID`, …) appear in the generated output
  data dictionary.
- **Backward-compat regression sweep:** full `testthat` run; ARIC round-trip
  (SPEC acceptance 1–2) must pass unchanged with the legacy single-definition,
  uncategorized-mapping workflow.
- **README/CLAUDE.md:** document the category library location
  (`inst/harmonizations/categories/`), naming conventions, and the two save
  modes.

---

## Sequencing and risk notes

- Milestones 7 → 8 → 9 are strictly ordered (schema before composition before UI).
  Milestone 10 depends on 7 only (category column references the vocabulary), so
  it can proceed in parallel with 9 if desired. Milestone 11 depends on 9 and 10.
- Highest-risk item: the `state$mappings` reshape in milestone 10 — it touches
  every consumer (`state_revalidate_mappings`, Mapping review, Rule editor exam
  compilation, Generate, Coverage). Mitigate by keeping the composed per-exam
  frame as the interface every downstream consumer sees, so only upload/validate
  code learns about slices.
- The split of the v1.7 bundled definition into categories requires a
  subject-matter pass (which of the 41 variables belongs to which category) —
  flag draft assignments for review rather than deciding silently.
- `output_file_pattern` currently has a fallback default in
  `generate_cleaning.R:101`; after D11, generation should assert it's operating
  on a study definition (`definition_kind(def) == "study"`) and error clearly if
  handed a category file.
