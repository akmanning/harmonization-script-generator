# Builds tests/fixtures/ministudy/: a small but *real* phs000280.v9.p3
# metadata bundle - one data_dict + var_report pair for each of the 10
# datasets the ARIC Exam 4 mapping uses - trimmed to the variables that
# mapping references (plus a few extras per dataset for search realism), so
# the Exam 4 mapping validates with zero errors against it while the fixture
# stays small enough to commit. Public NCBI metadata; no credentials needed.
#
# Run once from the repo root: Rscript data-raw/make_ministudy_fixture.R

pkgload::load_all(".", quiet = TRUE)

accession <- "phs000280.v9.p3"
mapping_path <- "inst/examples/ARIC/ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv"
out_dir <- "tests/testthat/fixtures/ministudy"
extras_per_dataset <- 3L

mapping <- parse_mapping_csv(mapping_path)$data
rows <- !is.na(mapping$variable_accession) & nzchar(trimws(mapping$variable_accession))
phv_bases <- unique(sub("\\..*$", "", trimws(mapping$variable_accession[rows])))
pht_bases <- unique(sub("\\..*$", "", trimws(mapping$dataset_accession[rows])))
message(length(phv_bases), " mapped variables across ", length(pht_bases), " datasets")

url <- ncbi_url_for_accession(accession)
all_files <- ncbi_list_files(url, accession)
wanted <- all_files[vapply(all_files, function(f) {
  any(vapply(pht_bases, function(pht) grepl(paste0("\\.", pht, "\\."), f), logical(1)))
}, logical(1))]
stopifnot(length(wanted) == 2L * length(pht_bases)) # one dict + one report per dataset

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
staging <- file.path(tempdir(), "ministudy_staging")
dir.create(staging, showWarnings = FALSE)

base_id <- function(x) sub("\\..*$", "", x)

for (f in wanted) {
  src <- file.path(staging, f)
  if (!file.exists(src) || file.size(src) == 0) {
    message("downloading ", f)
    utils::download.file(paste0(url, f), src, quiet = TRUE, mode = "wb")
  }
  doc <- xml2::read_xml(src)
  vars <- xml2::xml_find_all(doc, ".//variable")
  ids <- xml2::xml_attr(vars, "id")
  keep <- base_id(ids) %in% phv_bases
  # keep the first few non-mapped variables too, so searches have something
  # beyond the mapping to find
  extra_bases <- utils::head(unique(base_id(ids)[!keep]), extras_per_dataset)
  keep <- keep | base_id(ids) %in% extra_bases
  xml2::xml_remove(vars[!keep])
  xml2::write_xml(doc, file.path(out_dir, f))
  message(sprintf("  %s: kept %d/%d variable nodes", f, sum(keep), length(ids)))
}

# sanity check: ingest the trimmed bundle and validate the E4 mapping
old <- Sys.getenv("HSGEN_APP_DATA", unset = NA)
tmp <- tempfile("ministudy_check_")
dir.create(tmp)
Sys.setenv(HSGEN_APP_DATA = tmp)
summary <- ingest_study(out_dir, accession, source = "local")
message("ingested: ", summary$datasets_found, " datasets, ",
        summary$variables_indexed, " variables, ", summary$paired, " pairs")
def <- read_definition("inst/harmonizations/topmed_prediabetes_v1.7.yaml")
res <- validate_mapping(parse_mapping_csv(mapping_path), def)
errs <- res$findings[res$findings$severity == "error", , drop = FALSE]
if (nrow(errs) > 0) print(errs)
stopifnot(res$valid)
message("E4 mapping validates with zero errors against the ministudy fixture")
if (is.na(old)) Sys.unsetenv("HSGEN_APP_DATA") else Sys.setenv(HSGEN_APP_DATA = old)
unlink(tmp, recursive = TRUE)
