test_that("parse_data_dict reads dataset attributes", {
  dd <- parse_data_dict(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.ANTA.data_dict.xml"))
  expect_equal(dd$dataset$pht_id, "pht004032.v4")
  expect_equal(dd$dataset$study_id, "phs000280.v9")
  expect_equal(dd$dataset$participant_set, "3")
})

test_that("parse_data_dict reads variable name/description/type/unit", {
  dd <- parse_data_dict(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.ANTA.data_dict.xml"))
  waist <- dd$variables[dd$variables$var_name == "ANTA07A", ]
  expect_equal(nrow(waist), 1)
  expect_match(waist$description, "Waist girth")
  expect_equal(waist$type, "string")
  expect_equal(waist$unit, "cm")

  subj <- dd$variables[dd$variables$var_name == "SUBJECT_ID", ]
  expect_true(is.na(subj$unit))
})

test_that("parse_data_dict captures coded value definitions", {
  dd <- parse_data_dict(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.ANTA.data_dict.xml"))
  method_values <- dd$values[dd$values$phv_id == dd$variables$phv_id[dd$variables$var_name == "ANTA10"], ]
  expect_setequal(method_values$code, c("C", "P"))
  expect_setequal(method_values$label, c("Computer", "Paper"))
})

test_that("parse_data_dict errors clearly on a non-dict file", {
  expect_error(
    parse_data_dict(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.p3.ANTA.var_report.xml")),
    "Not a dbGaP data_dict file"
  )
})
