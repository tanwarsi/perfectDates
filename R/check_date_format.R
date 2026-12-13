#' @title Date Checking Function
#' @description Checks a date column against a selected date format and reports
#'   missing or invalid values. The function also prints counts of `VALID`, `INVALID`, and `MISSING` values.
#' @param X A data frame.
#' @param Y The name of the date column in `X`, supplied as a string. Only hyphenated dates are accepted.
#' @param choice Optional format selection: 1 for YYYY-MM-DD, 2 for MM-DD-YYYY, or 3 for DD-MM-YYYY. If omitted, the function prompts in interactive use and defaults to 1 otherwise.
#' @return A data frame containing rows with missing or invalid dates. The
#'   original row number and date are included, along with an `INVALID` or
#'   `MISSING` status.
#' @examples
#' check_date_format(hospitalizations, "date_recruitment")
#' @export

check_date_format <- function(X, Y, choice = NULL) {
  if (is.null(choice)) {
      choice <- if (interactive()) {
        utils::menu(
          c("YYYY-MM-DD", "MM-DD-YYYY", "DD-MM-YYYY"),
          title = paste(
            "Identify the current date format"
          )
        )
      } else {
        1L
      }
    }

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
  return(frame)
  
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
    return(frame)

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
   return(frame)
  } else {
    print("Try again with a valid selection")
  }
}
