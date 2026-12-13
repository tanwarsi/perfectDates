#' @title Date Checking Function
#' @description Checks a date column against a selected date format and reports
#'   missing or invalid values. Non-interactive calls default to YYYY-MM-DD.
#' @param X A data frame.
#' @param Y The name of the date column in `X`, supplied as a string.
#' @return A data frame containing rows with missing or invalid dates. The
#'   original row number and date are included, along with an `Invalid` or
#'   `Missing` status.
#' @examples
#' check_date_format(hospitalizations, "date_recruitment")
#' @export

check_date_format <- function(X, Y, format = NULL) {
  if (is.null(format)) {
    format <- utils::menu(
      c("YYYY-MM-DD", "MM-DD-YYYY", "DD-MM-YYYY"),
      title = "Identify the current date format (date delimiters may be - . , /)"
    )
  }
  choice <- format

  if (choice == 1) {
    X$date0 <- as.character(X[[Y]])
    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{4}[-.,/]\\d{2}[-.,/]\\d{2}$", X[[Y]]) &
                                     !is.na(lubridate::ymd(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::ymd(X[[Y]], quiet = TRUE), "%Y-%m-%d") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
  print(table(X$invalidOrMissing))

  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))

  frame<-data.frame(
        RowNumber = problemRows,
        Date = X$date0[problemRows],
        problem = X$invalidOrMissing[problemRows])
    print(frame)

      assign("choice", choice, envir = .GlobalEnv) #NEED TO ADD THIS 
      assign("frame", frame, envir = .GlobalEnv) #NEED TO ADD THIS

  } else if (choice == 2) {
    X$date0 <- as.character(X[[Y]])

    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{2}[-.,/]\\d{2}[-.,/]\\d{4}$", X[[Y]]) &
                                     !is.na(lubridate::mdy(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::mdy(X[[Y]], quiet = TRUE), "%m-%d-%Y") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
    print(table(X$invalidOrMissing))

    problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))

    frame<-data.frame(
        RowNumber = problemRows,
        Date = X$date0[problemRows],
        problem = X$invalidOrMissing[problemRows])
    print(frame)

   assign("choice", choice, envir = .GlobalEnv)
   assign("frame", frame , envir = .GlobalEnv)
    
  } else if (choice == 3) {
    X$date0 <- as.character(X[[Y]])

    X$invalidOrMissing <- ifelse(
                            is.na(X[[Y]]), 
                            "MISSING", 
                            ifelse(grepl("^\\d{2}[-.,/]\\d{2}[-.,/]\\d{4}$", X[[Y]]) &
                                     !is.na(lubridate::dmy(X[[Y]], quiet = TRUE)) &
                                     format(lubridate::dmy(X[[Y]], quiet = TRUE), "%d-%m-%Y") == X[[Y]],
                            "VALID",
                            "INVALID")
                          )   
    print(table(X$invalidOrMissing))

    problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))

    frame<-data.frame(
        RowNumber = problemRows,
        Date = X$date0[problemRows],
        problem = X$invalidOrMissing[problemRows])
    print(frame)
   assign("choice", choice, envir = .GlobalEnv)
   assign("frame", frame , envir = .GlobalEnv)

  } else {
    print("Try again with a valid selection")
  }
}
