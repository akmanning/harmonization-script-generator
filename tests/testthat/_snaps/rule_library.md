# map_values: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "Fast_E4"))
    Output
      # map_values: recode raw codes to the harmonized value set
      df <- df %>%
        dplyr::mutate(Fast_E4 = dplyr::case_when(
          is.na(Fast_E4) ~ "-9",
          Fast_E4 == "T" ~ "-9",
          TRUE ~ as.character(Fast_E4)
        ))

# unit_convert: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "INS_E4"))
    Output
      # unit_convert: INS_E4 * 6.945 (citation: PMC6501531 / NIDDK)
      df <- df %>%
        dplyr::mutate(INS_E4 = INS_E4 * 6.945)

# any_of: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "Reported_T2D_E4"))
    Output
      # any_of: true if any named input equals the target value
      df <- df %>%
        dplyr::mutate(Reported_T2D_E4 = dplyr::case_when(
          T2D_self_report_E4 == "1" | T2D_physician_diagnosis_E4 == "1" ~ "1",
          (is.na(T2D_self_report_E4) | T2D_self_report_E4 %in% c("-9")) & (is.na(T2D_physician_diagnosis_E4) | T2D_physician_diagnosis_E4 %in% c("-9")) ~ "-9",
          TRUE ~ "0"
        ))

# case_when_generic: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "out", allowed_columns = c("a", "b")))
    Output
      # case_when_generic: value-set derivation over named input columns
      df <- df %>%
        dplyr::mutate(out = dplyr::case_when(
          a == 1 & b == 1 ~ "1",
          a == 1 | b == 1 ~ "1",
          TRUE ~ "0"
        ))

# flag_with_exclusion_list: emitted code (snapshot), including the qualifier frequency table

    Code
      cat(compile_rule(skin_cancer_rule(), output = "CA_E4"))
    Output
      # flag_with_exclusion_list: yes/no + free-text qualifier, excluding listed qualifiers
      df <- df %>%
        dplyr::mutate(CA_E4 = dplyr::case_when(
          PHXB6F_derive_CA_E4 == "N" ~ "0",
          is.na(PHXB6F_derive_CA_E4) | PHXB6F_derive_CA_E4 != "Y" ~ "-9",
          PHXB6G_derive_CA_E4 %in% c("BASAL CELL FACE", "SKIN OF FACE", "SKIN CANCER") ~ "0",
          TRUE ~ "1"
        ))
      
      # qualifier frequency table (extend exclusion_list above as needed)
      print(table(df$PHXB6G_derive_CA_E4[df$PHXB6F_derive_CA_E4 == "Y"], useNA = "always"))

# conditional_value: emitted code (snapshot)

    Code
      cat(compile_rule(fg_rule(1), output = "FG_E4", allowed_columns = c("GLU_E4",
        "Fast_E4", "T2D_self_report_E4", "T2D_physician_diagnosis_E4",
        "T2D_treatment_E4", "Reported_T2D_E4")))
    Output
      # conditional_value: GLU_E4 passed through only when its conditions hold
      df <- df %>%
        dplyr::mutate(FG_E4 = dplyr::case_when(
          is.na(GLU_E4) ~ NA_real_,
          !((Fast_E4 == 1)) ~ NA_real_,
          ((T2D_self_report_E4 == 1) | (T2D_physician_diagnosis_E4 == 1) | (T2D_treatment_E4 == 1) | (Reported_T2D_E4 == 1)) ~ NA_real_,
          TRUE ~ GLU_E4
        ))

# threshold_flag: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "AGE_lt_25_E4"))
    Output
      # threshold_flag: Age_E4 < 25
      df <- df %>%
        dplyr::mutate(AGE_lt_25_E4 = dplyr::case_when(
          Age_E4 < 25 ~ "1",
          TRUE ~ "0"
        ))

# prior_exam_composite: emitted code (snapshot)

    Code
      cat(compile_rule(rule, output = "Prior_exam_diabetes_diagnosis"))
    Output
      # prior_exam_composite: diabetes status composite across prior exams
      df <- df %>%
        dplyr::mutate(Prior_exam_diabetes_diagnosis = dplyr::case_when(
          Diabetes_status_E1 == "T" & Diabetes_status_E3 == "T" ~ NA_character_,
          is.na(Diabetes_status_E1) & is.na(Diabetes_status_E3) ~ NA_character_,
          Diabetes_status_E1 == "1" | Diabetes_status_E3 == "1" ~ "1",
          TRUE ~ "0"
        ))

# constant: emitted code (snapshot) and execution

    Code
      cat(code)
    Output
      # constant: every row gets the fixed value "ARIC"
      df <- df %>%
        dplyr::mutate(Cohort = "ARIC")

# not_available_fill: emitted code (snapshot) and execution for categorical and continuous

    Code
      cat(compile_rule(cat_rule, output = "T2D_physician_diagnosis_E4"))
    Output
      # not_available_fill: source has no equivalent variable; fill with the missing-value convention
      df <- df %>%
        dplyr::mutate(T2D_physician_diagnosis_E4 = "-9")

