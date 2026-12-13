test_that("fix_dates works", {

  # Test YYYY-MM-DD (choice 1)
  expect_equal(
   fix_dates(hospitalizations, "date_recruitment", choice=1)[4, 3], "2026-01-15"
 )
  # Test MM-DD-YYYY (choice 2)
  expect_equal(
   fix_dates(hospitalizations, "date_recruitment", choice=2)[4, 3],
   "01-15-2026"
 )

  # Test DD-MM-YYYY (choice 3)
  expect_equal(
   fix_dates(hospitalizations, "date_recruitment", choice=3)[4, 3],
   "15-01-2026"
 )
}
)