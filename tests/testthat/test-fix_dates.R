test_that("fix_dates works", {
  expect_equal(fix_dates(hospitalizations, "date_recruitment")[3,5], "2016-01-01")
})


