test_that("lasi_nfhs_crosswalk maps LASI indicators to NFHS-1..5 accurately", {
  cw <- lasi_nfhs_crosswalk()
  expect_s3_class(cw, "tbl_df")
  expect_gte(nrow(cw), 40L)
  expect_true(all(c(
    "lasi_indicator", "lasi_name", "lasi_in_factsheet", "lasi_topic", "lasi_label",
    "lasi_source", "nfhs_indicator", "nfhs_name", "nfhs_topic", "nfhs_rounds",
    "nfhs_label", "comparability", "alethia_score", "harmonization_notes"
  ) %in% names(cw)))
  expect_true(all(cw$comparability %in% c("direct", "partial", "conceptual")))
  expect_true(all(cw$alethia_score >= 0 & cw$alethia_score <= 100))

  htn <- lasi_nfhs_crosswalk("measured_hypertension")
  expect_true(all(c("women_hypertension", "men_hypertension") %in% htn$nfhs_name))
  expect_true("direct" %in% htn$comparability)

  elec <- lasi_nfhs_crosswalk(18)
  expect_equal(elec$nfhs_name, "electricity")
  expect_equal(elec$comparability, "direct")

  diab <- lasi_nfhs_crosswalk("diabetes")
  expect_true(all(c("women_blood_sugar", "men_blood_sugar") %in% diab$nfhs_name))
  direct_only <- lasi_nfhs_crosswalk(comparability = "direct")
  expect_true(nrow(direct_only) >= 10L && all(direct_only$comparability == "direct"))

  # geriatric-only indicator has no NFHS match
  expect_message(adl <- lasi_nfhs_crosswalk("adl_any"), "no counterpart")
  expect_equal(nrow(adl), 0L)
})
