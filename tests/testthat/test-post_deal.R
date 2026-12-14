test_that("rate and quality outputs place registry identifiers first", {
  merged <- cr_merge(count_canreg(canregs))
  for (calculate in list(create_asr, create_quality, create_age_rate)) {
    result <- calculate(merged, year, sex, cancer, regicode)
    expect_identical(names(result)[1:4], c("regicode", "year", "sex", "cancer"))
    collapsed <- calculate(small_fbsws, year, sex, cancer)
    expect_identical(names(collapsed)[[1]], "regicode")
  }
  wide <- create_age_rate(merged, year, sex, cancer, regicode, format = "wide")
  expect_identical(names(wide)[1:4], c("regicode", "year", "sex", "cancer"))
})
