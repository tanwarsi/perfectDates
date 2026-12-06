#' @title Date Harmonizing Function
#' @description A function that returns rows with dates that do not match pre-specified date formats. When run non-interactively,
#'   the default format is YYYY-MM-DD (year-month-day).
#' @param X A data frame 
#' @param Y The name of the dates column in 'X' in the data frame provided as a string comment
#' @return Prints a summary and the rows with missing or invalid dates based on selected date format.
#' @examples
#' check_date_format(hospitalizations, "date_recruitment")
#' @export


## check_date_format: identify observations with invalid and missing dates based on a pre-specified format

check_date_format <- function(X, Y) {
  if (interactive()) {
  choice <- utils::menu(
    c("YYYY-MM-DD", "MM-DD-YYYY", "DD-MM-YYYY"),
    title = "Choose a date format, ignoring the date delimiter (e.g., '-', '/')"
  )
} else {
  choice <- 1
}

  if (choice == 1) {
    X$date0 <- as.character(X[[Y]])
    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{4}.\\d{2}.\\d{2}$", X[[Y]]) &
                                     !is.na(lubridate::ymd(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::ymd(X[[Y]], quiet = TRUE), "%Y-%m-%d") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
  print(table(X$invalidOrMissing))

  invalidRows <- which(X$invalidOrMissing == "INVALID")
  missingRows <- which(X$invalidOrMissing == "MISSING")

  print(data.frame(
          RowNumber = c(invalidRows, missingRows),
          Date = X$date0[c(invalidRows, missingRows)],
          Invalid = c(X$invalidOrMissing[invalidRows], rep(NA, length(missingRows))),
          Missing = c(rep(NA, length(invalidRows)), X$invalidOrMissing[missingRows])
        )
  )

  } else if (choice == 2) {
    X$date0 <- as.character(X[[Y]])

    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{2}.\\d{2}.\\d{4}$", X[[Y]]) &
                                     !is.na(lubridate::mdy(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::mdy(X[[Y]], quiet = TRUE), "%m-%d-%Y") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
    print(table(X$invalidOrMissing))

    invalidRows <- which(X$invalidOrMissing == "INVALID")
    missingRows <- which(X$invalidOrMissing == "MISSING")

    print(data.frame(
            RowNumber = c(invalidRows, missingRows),
            Date = X$date0[c(invalidRows, missingRows)],
            Invalid = c(X$invalidOrMissing[invalidRows], rep(NA, length(missingRows))),
            Missing = c(rep(NA, length(invalidRows)), X$invalidOrMissing[missingRows])
          )
    )
    
  } else if (choice == 3) {
    X$date0 <- as.character(X[[Y]])

    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{2}.\\d{2}.\\d{4}$", X[[Y]]) &
                                     !is.na(lubridate::dmy(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::dmy(X[[Y]], quiet = TRUE), "%d-%m-%Y") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
    print(table(X$invalidOrMissing))

    invalidRows <- which(X$invalidOrMissing == "INVALID")
    missingRows <- which(X$invalidOrMissing == "MISSING")

    print(data.frame(
            RowNumber = c(invalidRows, missingRows),
            Date = X$date0[c(invalidRows, missingRows)],
            Invalid = c(X$invalidOrMissing[invalidRows], rep(NA, length(missingRows))),
            Missing = c(rep(NA, length(invalidRows)), X$invalidOrMissing[missingRows])
          )
    )

  } else {
    print("Try again with a valid selection")
  }
}
