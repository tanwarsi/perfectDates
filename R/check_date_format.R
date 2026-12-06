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
  
  #menu
  if (interactive()) {
    choice <- utils::menu(
      c("YYYY-MM-DD", "MM-DD-YYYY", "DD-MM-YYYY"),
      title = "Choose a date format, ignoring the date delimiter (e.g., '-', '/')"
    )
  } else {
  choice <- 1
  }

#Store original DF  
X2<-X

#Determine date format  
X$parsedDate <- lubridate::parse_date_time(
  as.character(X[[Y]]),
  orders = c("ymd", "mdy", "dmy", "b d Y"),
  quiet = TRUE
)

#Setting date correction parameters
if (choice == 1) {
  X$correctedDate <- format(X$parsedDate, "%Y-%m-%d")
} else if (choice == 2) {
  X$correctedDate <- format(X$parsedDate, "%m-%d-%Y")
} else if (choice == 3) {
  X$correctedDate <- format(X$parsedDate, "%d-%m-%Y")
}

#Code for Y-M-D preffered date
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
  
  #Print count of missing or invalid numbers
  print(table(X$invalidOrMissing))
 
  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))

  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  
  #output
  print(data.frame(
        RowNumber = problemRows,
        Date = X$date0[problemRows],
        problem = X$invalidOrMissing[problemRows]))
  print("Corrected Data Set")
  X3
    
} 
#Code for M-Y-D preffered date
else if (choice == 2) {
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
  #Print count of missing or invalid numbers
  print(table(X$invalidOrMissing))
  
  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))
  
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  
  #Output
  print(data.frame(
    RowNumber = problemRows,
    Date = X$date0[problemRows],
    problem = X$invalidOrMissing[problemRows]
    )
  )
  X3
    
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
  #Print count of missing or invalid numbers
  print(table(X$invalidOrMissing))
  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  #output
  print(data.frame(
        RowNumber = problemRows,
        Date = X$date0[problemRows],
        problem = X$invalidOrMissing[problemRows],
      correctedDate = X$correctedDate[problemRows])
  )
  X3
} else {
    print("Try again with a valid selection")
  }
}
