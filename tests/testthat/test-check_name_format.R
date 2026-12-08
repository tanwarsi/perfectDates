test_that("check_date_format works", {
  if (choice == 1) {
    expect_equal(nrow(check_date_format(hospitalizations, "date_recruitment"))[1], 12)
  }
  else if (choice==2) {
    expect_equal(nrow(check_date_format(hospitalizations, "date_recruitment"))[1], 14)
  }
  else if (choice==3) {
    expect_equal(nrow(check_date_format(hospitalizations, "date_recruitment"))[1], 13)
  }
}
)

