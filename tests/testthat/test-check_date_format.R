# test_that("check_date_format works", {
#   if (choice==1){ #it only uses the choice from the actual function. if u choose a diff option for the test, or do test before, it won't work
#     expect_equal(nrow(check_date_format(frame, "RowNumber"))[1], 12)
#   }
#   else if (choice==2) {
#     expect_equal(nrow(check_date_format(frame, "RowNumber"))[1], 14)
#   }
#   else if(choice==3) {
#     expect_equal(nrow(check_date_format(frame, "RowNumber"))[1], 16)
#   }
# }
# )

test_that("check_date_format identifies invalid rows", {
  result <- check_date_format(hospitalizations, "date_recruitment",
                              format = 1)
  expect_equal(nrow(result), 12)
})

test_that("check_date_format identifies invalid rows", {
  result <- check_date_format(hospitalizations, "date_recruitment",
                              format = 2)
  expect_equal(nrow(result), 14)
})

test_that("check_date_format identifies invalid rows", {
  result <- check_date_format(hospitalizations, "date_recruitment",
                              format = 3)
  expect_equal(nrow(result), 16)
})