# Milestone 13: PIC-SURE as a second trait-data source (D16)

Adds a second way for the generated extraction script to obtain trait data:
the PIC-SURE API through the `picsure` R adapter
(<https://github.com/hms-dbmi/pic-sure-r-adapter-hpds>), alongside the
original dbGaP consent-group files. See SPEC 2.4, 4.4, acceptance 11 and D16.

## What was added

| piece | where |
|---|---|
| config fields, validation, concept-path expansion | `R/picsure_config.R`, `R/project_config.R` |
| planner + script-model builder | `R/generate_extraction_picsure.R` |
| method switch, extra files, README sections, raw-dd `CONCEPT_PATH` | `R/generate_scripts.R`, `inst/templates/README.md.tmpl` |
| generated-script runtime helpers | `inst/templates/picsure_functions.R` |
| chunk templates | `inst/templates/picsure_*.tmpl` |
| UI: Project tab card, Generate tab radio | `R/mod_project.R`, `R/mod_generate.R` |
| tests | `tests/testthat/test-generate_picsure.R`, `helper-picsure.R`, additions to `test-mod_project.R` / `test-mod_generate.R` |

## Design notes

- **One shared tail.** Only extraction differs. The PIC-SURE script ends with
  the same `extraction_outputs.R.tmpl` chunk, so the raw CSV name/schema is the
  dbGaP-file script's and the cleaning script is untouched. Generating both
  variants into one directory is possible (the extraction Rmds have different
  names) but they would share the raw dataframe and raw-dictionary file names;
  use separate output directories to compare them.
- **`picsure_functions.R` is a separate file**, copied only in PIC-SURE mode, so
  the dbGaP-file output stays byte-identical to pre-D16 output (verified
  against a clean checkout of the previous commit).
- **Testing without the package.** The helpers resolve the adapter through
  `picsure_ns()`, which honors `options(hsgen.picsure_ns = <environment>)`; the
  tests pass a mock namespace (`mock_picsure_ns()`) so the *generated Rmds* run
  end to end in CI with no network, token, Python, or `picsure` install.
- **Secrets.** The token never enters `params`, configs, or generated text -
  only the *name* of the environment variable does.

## Not verified against a live PIC-SURE server

This milestone was built from the adapter's source and docs, not a live
session. Check on the first real run: the concept-path template shape for the
target platform; which concepts carry the study `Subject_ID` and dbGaP subject
id (`subject_id_concept` / `dbgap_subject_id_concept` are optional and unset in
the example config); the name of the participant-id column in participant
results (the helper tries the known names, then falls back to the single
non-concept column); and whether categorical values arrive as codes or labels
(the generated QC section prints them).
