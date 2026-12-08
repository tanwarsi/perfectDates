#' @title Date Fixing Function
#' @description A function that accepts a data frame with a dates column and returns and the data frame with dates corrected to a pre-specified date format. When run non-interactively,
#'   the default format is YYYY-MM-DD (year-month-day). Ambiguous dates are identified as such.
#' @param X A data frame 
#' @param Y The name of the dates column in 'X' in the data frame provided as a string comment
#' @return Data frame entered amended with a new column with dates in the selected date format.
#' @examples
#' fix_dates(hospitalizations, "date_recruitment")
#' @export

fix_dates <- function(X, Y) {
  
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
  
  
  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))

  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  
  #output
  return(X3)    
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

  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))
  
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  
  #Output
  return(X3)
    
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
  #Store missing or invalid rows
  problemRows <- which(X$invalidOrMissing %in% c("INVALID", "MISSING"))
  
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)

  #output
  return(X3)
} else {
    print("Try again with a valid selection")
  }
}

