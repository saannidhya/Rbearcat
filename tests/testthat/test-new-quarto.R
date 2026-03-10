test_that("bcat_new_quarto rejects invalid type", {
  expect_error(bcat_new_quarto("invalid_type"), "should be one of")
})
