test_that("fix_dates works", {
  result <- fix_dates(hospitalizations, "date_recruitment")
  expected <- c("2026-01-15", "01-15-2026", "15-01-2026")[choice2]
  expect_equal(result[4, 3], expected)
})
