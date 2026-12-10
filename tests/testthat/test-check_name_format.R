test_that("check_date_format works", {
    expect_equal(nrow(check_date_format(hospitalizations, "date_recruitment"))[1], 12)

}
)

