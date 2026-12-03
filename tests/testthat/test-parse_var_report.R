test_that("parse_var_report reads dataset attributes", {
  vr <- parse_var_report(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.p3.ANTA.var_report.xml"))
  expect_equal(vr$dataset$dataset_name, "ANTA")
  expect_equal(vr$dataset$dataset_id, "pht004032.v4")
  expect_equal(vr$dataset$study_id, "phs000280.v9")
})

test_that("consent-group ids are split from the total entry (acceptance 0: FAST0802 enum table)", {
  vr <- parse_var_report(file.path(fixture_dir(), "phs000280.v9.pht004063.v4.p3.DERIVE13.var_report.xml"))
  fast <- vr$variables[vr$variables$var_name == "FAST0802", ]
  expect_setequal(fast$consent_group, c("total", "c1", "c2"))
  expect_true(all(fast$phv_id == "phv00204732.v3.p3"))

  total <- fast[fast$consent_group == "total", ]
  expect_equal(total$n, 15636)
  expect_equal(total$nulls, 0)

  enums <- vr$enums[vr$enums$phv_id == "phv00204732.v3.p3" & vr$enums$consent_group == "total", ]
  enums <- enums[order(enums$code), ]
  expect_equal(enums$code, c("0", "1", "T"))
  expect_equal(enums$count, c(519, 15046, 71))
  expect_equal(enums$label[enums$code == "1"], "Fasting 8 hours or more")
})

test_that("continuous stats match acceptance 0 (BMI01 mean 27.72, range 14.2-65.91)", {
  vr <- parse_var_report(file.path(fixture_dir(), "phs000280.v9.pht004063.v4.p3.DERIVE13.var_report.xml"))
  bmi <- vr$variables[vr$variables$var_name == "BMI01" & vr$variables$consent_group == "total", ]
  expect_equal(bmi$mean, 27.72)
  expect_equal(bmi$min, 14.2)
  expect_equal(bmi$max, 65.91)
  expect_equal(bmi$units, "Kg/(m2)")

  examples <- vr$examples[vr$examples$phv_id == bmi$phv_id & vr$examples$consent_group == "total", ]
  expect_gt(nrow(examples), 0)
})

test_that("sex counts are parsed", {
  vr <- parse_var_report(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.p3.ANTA.var_report.xml"))
  total_subject <- vr$variables[vr$variables$var_name == "SUBJECT_ID" & vr$variables$consent_group == "total", ]
  expect_equal(total_subject$male_count, 7030)
  expect_equal(total_subject$female_count, 8606)
})

test_that("parse_var_report errors clearly on a non-report file", {
  expect_error(
    parse_var_report(file.path(fixture_dir(), "phs000280.v9.pht004032.v4.ANTA.data_dict.xml")),
    "Not a dbGaP var_report file"
  )
})

test_that("top-coded stats (e.g. '>89') parse to NA without warnings; other junk still warns", {
  xml_for <- function(max_value) {
    f <- tempfile(fileext = ".var_report.xml")
    writeLines(c(
      '<data_table id="pht000001.v1.p1" study_id="phs000001.v1.p1" study_name="T" participant_set="1" date_created="x" dataset_id="pht000001.v1" name="TOP">',
      '<variable id="phv00000001.v1.p1" var_name="AGE" calculated_type="integer" reported_type="integer">',
      '<description>age</description>',
      sprintf('<total><stats><stat n="10" nulls="0" mean="60" sd="5" median="&gt;89" min="40" max="%s"/></stats></total>', max_value),
      '</variable>',
      '</data_table>'
    ), f)
    f
  }
  expect_no_warning(vr <- parse_var_report(xml_for("&gt;300")))
  expect_true(is.na(vr$variables$max))
  expect_true(is.na(vr$variables$median))
  expect_equal(vr$variables$min, 40)
  expect_equal(vr$variables$mean, 60)
  expect_warning(parse_var_report(xml_for("abc")), "NAs introduced by coercion")
})
