# One-off authoring script: converts the reference
# TOPMed_Prediabetes_data_dictionary_v1.7.csv into the YAML harmonization
# definition format (SPEC section 2.3), enriched with the `tags`,
# `derivation`, and `blanking_rules` structure that the generic
# import_definition_csv() deliberately does NOT infer (that function has no
# trait-specific knowledge; this script does, on purpose, and is not part of
# the reusable R/ package API - it is run once to produce the shipped
# inst/harmonizations/topmed_prediabetes_v1.7.yaml).
#
# The enrichment below is justified line-by-line from the source CSV's own
# `conditional_rules` / `missing_convention` / `description` text - see the
# comment above each block for the exact cells it is drawn from.

pkgload::load_all(".")

def <- import_definition_csv(
  "inst/harmonizations/TOPMed_Prediabetes_data_dictionary_v1.7.csv",
  name = "TOPMed_Prediabetes",
  version = "1.7",
  date = "2026-08-19",
  contacts = list("amanning@broadinstitute.org"),
  label = "Prediabetes",
  validate = FALSE
)

variable_names <- vapply(def$variables, function(v) v$name, character(1))
by_name <- function(name) which(variable_names == name)

# --- tags -------------------------------------------------------------
# Group 1, "t2d_glycemic": T2D_self_report_EX, T2D_physician_diagnosis_EX,
# T2D_treatment_EX, and Reported_T2D_EX all carry the identical
# conditional_rules text "Set to NA if T1D_EX=1, SDM_EX=1, AGE_lt_25_EX=1, or
# PRG_EX=1" - one shared blanking trigger, expressed as a tag + rule below
# rather than repeated per variable.
t2d_glycemic <- c("T2D_self_report_EX", "T2D_physician_diagnosis_EX", "T2D_treatment_EX", "Reported_T2D_EX")

# Group 2, "fasting_dependent": Fast_EX's own conditional_rules cell says
# "If Fast_EX = 0, set fasting glucose (FG_EX) and fasting insulin (INS_EX)
# to NA" - naming both variables explicitly.
fasting_dependent <- c("FG_EX", "INS_EX")

for (nm in t2d_glycemic) def$variables[[by_name(nm)]]$tags <- list("t2d_glycemic")
for (nm in fasting_dependent) def$variables[[by_name(nm)]]$tags <- list("fasting_dependent")

# --- derivation ---------------------------------------------------------
# FG_EX description: "Fasting glucose level; non-missing only if glucose
# measurement is available and Fast_EX = 1" -> derived from GLU_EX ("any
# available glucose measurement"), gated on Fast_EX == 1. This is SPEC
# section 2.3's own worked example.
def$variables[[by_name("FG_EX")]]$derivation <- list(
  rule = "conditional_value",
  value_from = "GLU_EX",
  conditions = list("Fast_EX == 1"),
  `else` = "NA"
)

# RNDGL_EX description: "Random glucose; non-missing only if glucose
# measurement is available and Fast_EX = 0, or if fasting status is not
# collected at exam" -> same shape, gated on Fast_EX == 0. (The "fasting
# status not collected" alternative is not separately structured here - it
# remains fully readable in the preserved `description`/`missing_convention`
# text; encoding it would require the rule engine, built in milestone 4.)
def$variables[[by_name("RNDGL_EX")]]$derivation <- list(
  rule = "conditional_value",
  value_from = "GLU_EX",
  conditions = list("Fast_EX == 0"),
  `else` = "NA"
)

# Prior_exam_diabetes_diagnosis(_gly): SPEC section 5.3 names a dedicated
# rule type for exactly this ("prior_exam_composite ... covers
# Prior_exam_diabetes_diagnosis"). No inputs are hard-coded here: which
# prior-exam columns feed it is cohort-specific (e.g. ARIC E4 uses
# DIABTS03 from DERIVE13 and DIABTS34 from DERIVE37 - see SPEC section 5,
# item 5) and is supplied later per-cohort via the mapping CSV's helper
# rows, not baked into the definition.
def$variables[[by_name("Prior_exam_diabetes_diagnosis")]]$derivation <- list(rule = "prior_exam_composite")
def$variables[[by_name("Prior_exam_diabetes_diagnosis_gly")]]$derivation <- list(rule = "prior_exam_composite")

# --- blanking_rules -------------------------------------------------------
def$blanking_rules <- list(
  list(
    when = "T1D_EX == 1 | SDM_EX == 1 | AGE_lt_25_EX == 1 | PRG_EX == 1",
    set_na = list(list(group = "t2d_glycemic"))
  ),
  list(
    when = "Fast_EX == 0",
    set_na = list(list(group = "fasting_dependent"))
  )
)

assert_valid_definition(def)
write_definition(def, "inst/harmonizations/topmed_prediabetes_v1.7.yaml")
cat("Wrote inst/harmonizations/topmed_prediabetes_v1.7.yaml (", length(def$variables), "variables )\n")
