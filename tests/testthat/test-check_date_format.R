test_that("check_date_format works", {

  # Test YYYY-MM-DD (choice 1)
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 1)),
    12
  )
3
  # Test MM-DD-YYYY (choice 2)
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 2)),
    14
  )

  # Test DD-MM-YYYY (choice 3)
  expect_equal(
    nrow(check_date_format(hospitalizations, "date_recruitment", choice = 3)),
    16
  )

})
