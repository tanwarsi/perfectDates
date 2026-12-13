#' @title Date Fixing Function
#' @description A function that accepts a data frame with a dates column and returns the data frame with a new column with dates corrected to a pre-specified date format. When run non-interactively,
#'   the default format is YYYY-MM-DD (year-month-day). Ambiguous dates are identified as such.
#' @param X A data frame 
#' @param Y The name of the dates column in 'X' in the data frame provided as a string comment
#' @param choice Optional format selection: 1 for YYYY-MM-DD, 2 for MM-DD-YYYY, or 3 for DD-MM-YYYY. If omitted, the function prompts in interactive use and defaults to 1 otherwise.
#' @return Data frame entered amended with a new corrected column with dates formatted according to the user's choice.
#'  The original date column is unchanged. Ambiguous dates are marked 'ambiguous' and dates that cannot be parsed become NA. 
#' @examples
#' fix_dates(hospitalizations, "date_recruitment")
#' @export

fix_dates <- function(X, Y, choice = NULL) {
  #menu
  if (is.null(choice)) {
      choice <- if (interactive()) {
        utils::menu(
          c("YYYY-MM-DD", "MM-DD-YYYY", "DD-MM-YYYY"),
          title = paste(
            "Identify the current date format",
            "(date delimiters may be -, ., , or /)"
          )
        )
      } else {
        1L
      }
    }
  
  #Store original DF  
  X2<-X

  #Determine date format  
  X$parsedDate <- lubridate::parse_date_time(
    as.character(X[[Y]]),
    orders = c("ymd", "mdy", "dmy"),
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

  #Y-M-D
  if (choice == 1) {
    #parse
    X$date0 <- as.character(X[[Y]])
    
    #Mutate dataset to have column of corrected data set
    X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  
    #flag ambiguous dates
    parsed_mdy <- lubridate::mdy(X$date0 , quiet = TRUE)
    parsed_dmy <- lubridate::dmy(X$date0 , quiet = TRUE)
    ambiguous <- !is.na(parsed_mdy) &
              !is.na(parsed_dmy) &
              parsed_mdy != parsed_dmy
    X3$corrected[ambiguous] <- "ambiguous"
  
    #output
    return(X3)   
  } 
#Code for M-Y-D preffered date
else if (choice == 2) {
  X$date0 <- as.character(X[[Y]])
  
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  #flag ambiguous dates
  parsed_mdy <- lubridate::mdy(X$date0 , quiet = TRUE)
  parsed_dmy <- lubridate::dmy(X$date0 , quiet = TRUE)

  ambiguous <- !is.na(parsed_mdy) &
             !is.na(parsed_dmy) &
             parsed_mdy != parsed_dmy

  X3$corrected[ambiguous] <- "ambiguous"
  #Output
  return(X3)
  
} else if (choice == 3) {
    X$date0 <- as.character(X[[Y]])
  
  #Mutate dataset to have column of corrected data set
  X3 <- X2 |>dplyr::mutate(corrected = X$correctedDate)
  parsed_mdy <- lubridate::mdy(X$date0 , quiet = TRUE)
  parsed_dmy <- lubridate::dmy(X$date0 , quiet = TRUE)

  ambiguous <- !is.na(parsed_mdy) &
              !is.na(parsed_dmy) &
              parsed_mdy != parsed_dmy

  X3$corrected[ambiguous] <- "ambiguous"
  
  #output
  return(X3)
} else {
    print("Try again with a valid selection")
  }


}

