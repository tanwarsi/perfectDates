test_that("fix_dates works", {

  if (choice2==1){
    expect_equal(
   fix_dates(hospitalizations, "date_recruitment")[4, 3],
   "2026-01-15"
 )
  }
  else if (choice2==2) {
    expect_equal(
   fix_dates(hospitalizations, "date_recruitment")[4, 3],
   "01-15-2026"
 )
  }
  else if(choice2==3) {
    expect_equal(
   fix_dates(hospitalizations, "date_recruitment")[4, 3],
   "15-01-2026"
 )
  }
 
})



