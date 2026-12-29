test_that("adult equations start at 18 years for females and 20 years for males", {
  # Hankinson et al (1999), tables 4 and 5, Caucasian, FEV1
  female19 <- 0.4333 - 0.00361*19 - 0.000194*19^2 + 0.00011496*165^2
  male19 <- -0.7453 - 0.04106*19 + 0.004477*19^2 + 0.00014098*175^2
  expect_equal(pred_NHANES3(19, 1.65, 2), female19)
  expect_equal(pred_NHANES3(19, 1.75, 1), male19)
  expect_equal(LLN_NHANES3(19, 1.65, 2), female19 - (0.00011496 - 0.00009283)*165^2)
  expect_equal(zscore_NHANES3(19, 1.65, 2, FEV1=female19), 0)

  # still the equation for youths just below 18 years
  expect_equal(pred_NHANES3(17, 1.65, 2), -0.8710 + 0.06537*17 + 0.00011496*165^2)
})
