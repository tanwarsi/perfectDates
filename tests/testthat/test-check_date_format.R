
test_that("check_date_format works", {

  # Test YYYY-MM-DD
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 1)),
    12
  )

  # Test MM-DD-YYYY
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 2)),
    14
  )

  # Test DD-MM-YYYY
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 3)),
    16
  )

})
