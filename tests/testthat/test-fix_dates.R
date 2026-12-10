test_that("fix_dates works", {
  expect_equal(
    fix_dates(hospitalizations, "date_recruitment")[5, 3],
    "2016-01-01"
  )
})


