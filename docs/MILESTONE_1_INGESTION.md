# Milestone 1: Ingestion & Variable Search

Implements SPEC section 2.2 (study variable catalog) and the "Study ingestion"
tab's back-end (SPEC section 3.1): parsing dbGaP `data_dict.xml` /
`var_report.xml` metadata, loading it into a local SQLite catalog, and
searching it. All functions are metadata-only — none of them ever read
subject-level phenotype data.

Every example below has been run against the real ARIC `phs000280.v9.p3`
metadata bundle; the numbers shown (variable counts, BMI01's mean, FAST0802's
enum table) are actual values, not illustrative placeholders.

```r
pkgload::load_all(".")   # or library(hsgen) once installed
```

---

## 1. Where the catalog lives

`app_data_dir()` returns (and creates) the app's local data directory. It
honors `HSGEN_APP_DATA` so tests and Terra deployments can redirect it; the
default is `tools::R_user_dir("hsgen", "data")`.

```r
app_data_dir()
#> "/Users/amanning/Library/Application Support/org.R-project.R/R/hsgen"

catalog_db_path()
#> ".../hsgen/catalog.sqlite"

study_staging_dir("phs000280.v9.p3")
#> ".../hsgen/studies/phs000280.v9.p3"   # created if it didn't exist
```

To keep an example or test run isolated (as every example in this doc does),
point `HSGEN_APP_DATA` at a scratch directory first:

```r
Sys.setenv(HSGEN_APP_DATA = tempfile("hsgen_demo_"))
```

---

## 2. Parsing a single XML file

You rarely need these directly (`ingest_study()` calls them), but they're
useful for inspecting one file, or for understanding what the catalog stores.

### `parse_data_dict(path)` — the coding definitions

```r
dd <- parse_data_dict("phs000280.v9.pht004032.v4.ANTA.data_dict.xml")

dd$dataset
#>         pht_id     study_id participant_set             date_created
#> 1 pht004032.v4 phs000280.v9               3 Mon Sep 22 18:27:37 2025

subset(dd$variables, var_name == "ANTA07A")
#>           phv_id var_name                                     description   type unit
#> 13 phv00203159.v3  ANTA07A [Body size]. Waist girth (to the nearest cm)... string   cm

subset(dd$values, phv_id == dd$variables$phv_id[dd$variables$var_name == "ANTA10"])
#>            phv_id code    label
#> 1 phv00510479.v2    C Computer
#> 2 phv00510479.v2    P    Paper
```

### `parse_var_report(path)` — the observed statistics

```r
vr <- parse_var_report("phs000280.v9.pht004063.v4.p3.DERIVE13.var_report.xml")

# BMI01: continuous variable (acceptance-criterion values)
bmi <- subset(vr$variables, var_name == "BMI01" & consent_group == "total")
bmi[, c("mean", "sd", "median", "min", "max", "units")]
#>    mean    sd median  min   max   units
#> 27.72 5.373  26.89 14.2 65.91 Kg/(m2)

# FAST0802: categorical variable - the enum (coded-value frequency) table
subset(vr$enums, phv_id == "phv00204732.v3.p3" & consent_group == "total")
#>              phv_id consent_group code                                          label count
#> 1 phv00204732.v3.p3         total    1                        Fasting 8 hours or more 15046
#> 2 phv00204732.v3.p3         total    0                    Not fasting 8 hours or more   519
#> 3 phv00204732.v3.p3         total    T Missing (fasting status cannot be determined)    71
```

`consent_group` is `"total"` for the study-wide entry, or `"c1"`/`"c2"`/...
for each consent group's own entry (same variable, same `phv_id`, repeated
per group) — both are returned so per-consent detail stays accessible per
SPEC 2.2, even though the catalog's primary `variables` row only stores the
total.

---

## 3. Ingesting a study into the catalog

All three fetch paths (local / NCBI / GCS) funnel into the same core,
[`ingest_study()`](../R/catalog.R), which pairs `*.data_dict.xml` and
`*.var_report.xml` files by dataset (`pht`) id, and replaces that study's rows
idempotently (safe to re-run).

### 3a. Local folder (`local_fetch_and_ingest()`)

```r
summary <- local_fetch_and_ingest(
  dir = "tests/testthat/fixtures/phs000280_sample",
  accession = "phs000280.v9.p3"
)
str(summary)
#> List of 6
#>  $ datasets_found   : int 3
#>  $ variables_indexed: int 504
#>  $ paired           : int 2
#>  $ dict_only        : int 1
#>  $ report_only      : int 0
#>  $ warnings         : chr "No var_report matched for dataset pht000114.v5 (...GENEVA_ARIC_Subject_Phenotypes.data_dict.xml) - ingested definitions only, no statistics."
```

A dataset present in only one of the two file types (real-world example: the
17 ARIC datasets shared with the GENEVA/CHARGE/CCDG consortium projects,
whose `var_report` lives under a *different* phs accession) is still
ingested — with reduced detail — and reported back as a warning rather than
silently dropped or silently failing the whole run.

### 3b. NCBI public metadata (no credentials — works off Terra, testable in CI)

```r
url <- ncbi_url_for_accession("phs000280.v9.p3")
url
#> "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/"

files <- ncbi_list_files(url, "phs000280.v9.p3")
length(files)
#> [1] 813
table(sub(".*\\.(data_dict|var_report)\\.xml$", "\\1", files))
#> data_dict var_report
#>       415        398

summary <- ncbi_fetch_and_ingest(
  url, "phs000280.v9.p3",
  progress = function(done, total, fn) if (done %% 100 == 0) message(done, "/", total)
)
str(summary)
#> List of 8
#>  $ datasets_found        : int 415
#>  $ variables_indexed     : int 32388
#>  $ paired                : int 398
#>  $ dict_only             : int 17
#>  $ report_only           : int 0
#>  $ warnings              : chr [1:17] ...
#>  $ files_downloaded      : int 813
#>  $ files_skipped_existing: int 0
```

Re-running `ncbi_fetch_and_ingest()` with the same `dest_dir` skips files
already downloaded (`files_skipped_existing`) and re-parses/re-ingests, so an
interrupted run resumes cheaply and a re-ingest always reflects the files on
disk.

### 3c. GCS workspace bucket (Terra only; requires `gsutil` on PATH and authenticated)

```r
gsutil_available()
#> [1] TRUE   # FALSE off-Terra; gcs_fetch_and_ingest() errors clearly in that case

summary <- gcs_fetch_and_ingest(
  bucket_prefix = "gs://fc-secure-xxxxxxxx/dbgap/",
  accession = "phs000280.v9.p3"
)
```

Internally this runs `gsutil ls` across `**` (recursing into consent-group
subfolders like `phs000280.v9.p3.c1/`) for `*phs000280*data_dict.xml` and
`*phs000280*var_report.xml` separately, then `gsutil -m cp` the matches to
`study_staging_dir(accession)` before calling the same `ingest_study()` core.
A real "no objects matched" result for one of the two patterns is treated as
zero files (common — not every dataset has both file types yet); any other
`gsutil` failure (auth, missing bucket, `gsutil` not installed) propagates
verbatim so the UI can show the operator the real error.

---

## 4. Querying what's been ingested

```r
list_studies()
#>         accession   phs_id version participant_set source          ingested_at
#> 1 phs000280.v9.p3 phs000280      v9              p3   ncbi 2026-08-19T03:21:22
```

Because the catalog is a plain SQLite file under `app_data_dir()`, closing R
and reopening it (a fresh `open_catalog_db()` call, e.g. after restarting the
Shiny app) sees the same data with no re-ingestion needed:

```r
con <- open_catalog_db()
DBI::dbGetQuery(con, "SELECT count(*) FROM variables")
#>   count(*)
#> 1    32388
DBI::dbDisconnect(con)
```

To remove a study before re-ingesting it under different settings (or just to
clean up), `remove_study()` deletes its rows from every table:

```r
con <- open_catalog_db()
remove_study(con, "phs000280.v9.p3")
DBI::dbDisconnect(con)
```

---

## 5. Searching variables — `search_variables()`

Matches (case-insensitively) against variable name, phv accession,
description, dataset name, and coded-value labels, via a precomputed
`search_text` field. This is the function behind the Study ingestion tab's
"search 'waist'" acceptance test:

```r
res <- search_variables("waist")
res[res$dataset_name %in% c("ANTA", "DERIVE13"), c("var_name", "dataset_name", "description")]
#>    var_name dataset_name                                                     description
#> 13  ANTA07A         ANTA [Body size]. Waist girth (to the nearest cm). Q7a [Anthropometry...
#> 17 WSTHPR01     DERIVE13                    Waist-to-hip ratio [Cohort Visit Derived Var...
```

Across the full ARIC catalog `res` has 30 rows spanning every visit's
anthropometry form (`ANTA`/`ANTB`/`ANTC04`/`ANTD05`/`ANT_V5`-`ANT_V7`) and
every exam's derived waist-to-hip ratio (`DERIVE13`, `DERIVE37`, `DERIVE48`,
`DERIVE53`, `DERIVE61`, `DERIVE71`, `DERIVE2_10`) — plus the same variables
duplicated (lowercase names) under the dict-only `GENEVA_ARIC_Subject_Phenotypes`
companion dataset, and a handful of consortium-specific case-control flags
(`in_whr` in the CHARGE exome/genome datasets). This matches SPEC's
acceptance criterion 0 ("search 'waist' returns WSTHPR/ANT* variables across
visits").

Optional filters narrow the same search:

```r
# restrict to one dataset (by pht accession)
search_variables("waist", dataset_accession = "pht004032.v4")

# restrict to one ingested study
search_variables("waist", study_accession = "phs000280.v9.p3")

# restrict to a type
search_variables(type_filter = "encoded value")

# search matches description text and coded-value labels too, not just names
search_variables("fasting 8 hours")$var_name
#> [1] "FAST0802"
```

### Variable detail — `get_variable_detail()`

Everything the "variable detail panel" (SPEC 3, Target editor tab) needs to
render for one variable: the row itself, dict-defined coded values,
var_report enum/example tables (total group), and per-consent-group stats.

bmi_hits <- search_variables("BMI01")
bmi_id <- bmi_hits$phv_id[bmi_hits$var_name == "BMI01"]   # exact match; see note below
detail <- get_variable_detail(bmi_id)

detail$variable[, c("var_name", "mean", "sd", "min", "max", "units", "n", "nulls")]
#>   var_name  mean    sd  min   max   units     n nulls
#> 1    BMI01 27.72 5.373 14.2 65.91 Kg/(m2) 15611    25

fast_hits <- search_variables("FAST0802")
fast_id <- fast_hits$phv_id[fast_hits$var_name == "FAST0802"]   # exact match; see note below
detail <- get_variable_detail(fast_id)
detail$enums[order(detail$enums$code), c("code", "label", "count")]
#>   code                                          label count
#> 2    0                    Not fasting 8 hours or more   519
#> 1    1                        Fasting 8 hours or more 15046
#> 3    T Missing (fasting status cannot be determined)    71

detail$consent_stats[, c("consent_group", "n", "nulls")]
#>   consent_group     n nulls
#> 1         total 15636     0
#> 2            c1 15129     0
#> 3            c2   507     0
```

> **Note on case-insensitive search:** the ARIC bundle also contains
> *dict-only* `bmi01` and `fast0802` variables (lowercase; both from the same
> companion `GENEVA_ARIC_Subject_Phenotypes` dataset, whose `var_report`
> lives under `phs000090.v9`, not `phs000280.v9` — see [`dict_only`
> warnings](#3-ingesting-a-study-into-the-catalog)). Searching `"BMI01"` or
> `"FAST0802"` returns both the GENEVA dict-only row (no stats) and the
> DERIVE13 row with real data, so filter on `var_name == "BMI01"` (exact
> case) or `dataset_accession` when you need the specific one, as above.

---

## 6. Utility functions

```r
parse_phs_accession("phs000280.v9.p3")
#> $phs
#> [1] "phs000280"
#> $v
#> [1] "v9"
#> $p
#> [1] "p3"
#> $accession
#> [1] "phs000280.v9.p3"

expand_path_template(
  "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/",
  list(phs = "phs000280", v = "v9", p = "p3")
)
#> "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/"

build_search_text("ANTA07A", "Waist girth", "ANTA", c("Computer", "Paper"))
#> "anta07a waist girth anta computer paper"
```

---

## 7. Full worked example (reproduces SPEC acceptance criterion 0)

```r
Sys.setenv(HSGEN_APP_DATA = tempfile("hsgen_demo_"))
pkgload::load_all(".")

url <- ncbi_url_for_accession("phs000280.v9.p3")
summary <- ncbi_fetch_and_ingest(url, "phs000280.v9.p3")

stopifnot(summary$datasets_found == 415)
stopifnot(summary$paired == 398, summary$dict_only == 17)

waist <- search_variables("waist")
stopifnot(any(waist$var_name == "ANTA07A"), any(grepl("^WSTHPR", waist$var_name)))

fast <- get_variable_detail(
  search_variables("FAST0802")$phv_id[search_variables("FAST0802")$var_name == "FAST0802"]
)
enums <- fast$enums[order(fast$enums$code), ]
stopifnot(identical(enums$count, c(519L, 15046L, 71L)), fast$variable$n == 15636)

bmi <- get_variable_detail(
  search_variables("BMI01")$phv_id[search_variables("BMI01")$var_name == "BMI01"]
)
stopifnot(bmi$variable$mean == 27.72, bmi$variable$min == 14.2, bmi$variable$max == 65.91)

message("Acceptance criterion 0: PASS")
```

---

## 8. Running the test suite

```bash
Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat")'
```

The two tests in `test-fetch_ncbi.R` that hit the real NCBI URL are skipped
by default (`skip_if_offline()`, plus `skip_on_cran()` when `NOT_CRAN` isn't
set). Set `NOT_CRAN=true` to include them:

```bash
NOT_CRAN=true Rscript -e 'pkgload::load_all("."); testthat::test_dir("tests/testthat")'
```

`tests/testthat/fixtures/phs000280_sample/` holds five real files downloaded
from the NCBI mirror (ANTA + DERIVE13 dict/report pairs, plus one dict-only
GENEVA file) so the unit tests exercise the parsers and ingestion against
actual dbGaP output, not synthetic stand-ins.
