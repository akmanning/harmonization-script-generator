# One-off authoring script: splits the bundled study-level definition
# inst/harmonizations/topmed_prediabetes_v1.7.yaml into category-level
# definition files under inst/harmonizations/categories/ (decision D9:
# filenames variable_category_<category_name>.yaml).
#
# The Demographic_variables and dbGAP_variables categories are NOT written
# here - those two are the externally provided reference files, adopted
# verbatim as seed library entries. This script covers the remaining 32
# variables. The original study-level YAML is left untouched, so all
# existing tests and workflows keep working.
#
# Variable-to-category assignments reviewed 2026-08-26:
#   - T2D_treatment_EX sits in Diabetes_status_variables (it shares the
#     t2d_glycemic blanking tag with the other Reported-T2D components),
#     not Medication_variables.
#   - Fast_EX (fasting status) sits in Glycemic_variables because the
#     fasting_dependent blanking rule and the FG/RNDGL derivations are
#     defined over it (confirmed by reviewer).
#   - CA_EX is a cancer variable (own category); SBP/DBP are blood
#     pressure variables (own category); Cardiovascular_variables holds
#     only the prevalent-disease flags CAD/CVD (per reviewer).

pkgload::load_all(".")

study <- read_definition("inst/harmonizations/topmed_prediabetes_v1.7.yaml")

# Draft assignments for the 32 variables not covered by the two seed
# categories (Demographic_variables: Study_Site, Attended_exam_EX, Age_EX,
# Sex; dbGAP_variables: Cohort, Cohort_Phase, dbGaP_Subject_ID, Subject_ID,
# Cohort_ID).
assignments <- list(
  Diabetes_status_variables = list(
    label = "Diabetes status",
    variables = c(
      "T2D_self_report_EX", "T2D_physician_diagnosis_EX", "T2D_treatment_EX",
      "Reported_T2D_EX", "T1D_EX", "SDM_EX", "AGE_lt_25_EX", "PRG_EX",
      "Prior_exam_diabetes_diagnosis", "Prior_exam_diabetes_diagnosis_gly"
    )
  ),
  Glycemic_variables = list(
    label = "Glycemic measures",
    variables = c("Fast_EX", "GLU_EX", "FG_EX", "RNDGL_EX", "INS_EX", "HbA1c_EX", "TwohrG_EX")
  ),
  Anthropometry_variables = list(
    label = "Anthropometry",
    variables = c("BMI_EX", "PBF_EX", "HC_EX", "WC_EX", "WHR_EX")
  ),
  Cardiovascular_variables = list(
    label = "Cardiovascular",
    variables = c("CAD_EX", "CVD_EX")
  ),
  Cancer_variables = list(
    label = "Cancer",
    variables = c("CA_EX")
  ),
  Blood_pressure_variables = list(
    label = "Blood pressure",
    variables = c("SBP_EX", "DBP_EX")
  ),
  Medication_variables = list(
    label = "Medications",
    variables = c("Lipid_med_EX", "HT_med_EX")
  ),
  Lipid_variables = list(
    label = "Lipids",
    variables = c("HDL_EX", "LDL_EX", "TG_EX")
  )
)

seed_covered <- c(
  "Study_Site", "Attended_exam_EX", "Age_EX", "Sex",                          # Demographic_variables
  "Cohort", "Cohort_Phase", "dbGaP_Subject_ID", "Subject_ID", "Cohort_ID"     # dbGAP_variables
)

# Coverage check: seed categories + assignments must partition the study
# definition's variable set exactly (no misses, no double-assignment).
study_names <- vapply(study$variables, function(v) v$name, character(1))
assigned <- c(seed_covered, unlist(lapply(assignments, `[[`, "variables"), use.names = FALSE))
if (anyDuplicated(assigned)) {
  stop("Variable(s) assigned to more than one category: ",
       paste(unique(assigned[duplicated(assigned)]), collapse = ", "))
}
if (!setequal(assigned, study_names)) {
  stop(
    "Assignment does not partition the study definition. Missing: ",
    paste(setdiff(study_names, assigned), collapse = ", "),
    "; unknown: ", paste(setdiff(assigned, study_names), collapse = ", ")
  )
}

# Each blanking rule travels to the (single) category holding the variables
# its set_na targets resolve to; the study-level definition keeps carrying
# all rules, so nothing is lost if a category file is never re-composed.
tag_to_category <- function(tag) {
  holders <- study_names[vapply(study$variables, function(v) tag %in% v$tags, logical(1))]
  cats <- names(Filter(function(a) any(holders %in% a$variables), assignments))
  if (length(cats) != 1) {
    stop("Blanking tag '", tag, "' spans categories: ", paste(cats, collapse = ", "))
  }
  cats
}

rules_by_category <- list()
for (rule in study$blanking_rules) {
  targets <- vapply(rule$set_na, function(t) if (is.list(t)) tag_to_category(t$group) else {
    cats <- names(Filter(function(a) t %in% a$variables, assignments))
    if (length(cats) != 1) stop("Blanking target '", t, "' not in exactly one category")
    cats
  }, character(1))
  cat <- unique(targets)
  if (length(cat) != 1) stop("A blanking rule's targets span categories: ", paste(cat, collapse = ", "))
  rules_by_category[[cat]] <- c(rules_by_category[[cat]], list(rule))
}

out_dir <- "inst/harmonizations/categories"
for (category_name in names(assignments)) {
  a <- assignments[[category_name]]
  def <- list(
    harmonization = list(
      category_name = category_name,
      version = "1",
      date = "2026-08-26",
      contacts = study$harmonization$contacts,
      label = a$label,
      visit_placeholder = study$harmonization$visit_placeholder,
      missing_codes = study$harmonization$missing_codes
    ),
    variables = study$variables[match(a$variables, study_names)]
  )
  if (!is.null(rules_by_category[[category_name]])) {
    def$blanking_rules <- rules_by_category[[category_name]]
  }
  path <- file.path(out_dir, sprintf("variable_category_%s.yaml", category_name))
  write_definition(def, path)
  cat("Wrote", path, "(", length(def$variables), "variables )\n")
}
