# perfectDates
This R package includes a function, check_date_format(), that returns the rows of a data frame with missing or invalid dates based on the pre-specified date format of the user. It also includes a function, fix_dates(), that adds a corrected column with parseable dates converted to the selected format. Ambiguous dates are marked ambiguous; unparseable dates are missing. When run interactively, each function asks the user to select the date format to check or use. When run non-interactively and no choice is supplied, the format defaults to YYYY-MM-DD.

## Rationale
The goal of the perfectDates package is to help with the cleaning of date data. Specifically, this package allows users to understand the formatting of date data, identify incorrectly formatted date data, and convert date data into a new format.

## Example
For example, check_date_format can be used to identify which dates do not match the user-select date format in a data frame including the date of recruitment for a study with hospitalized patients as participants. fix_dates can then be used to convert the parseable recruitment dates to a user-specified date format.

```{r}
check_date_format(hospitalizations, "date_recruitment")
fix_dates(hospitalizations, "date_recruitment")
```

## How to install perfectDates in r
```{r}
install.packages("devtools")
library(devtools)
devtools::install_github("tanwarsi/perfectDates")
library(perfectDates)
```

## Credits
This function was created by Tasnim Anwar-Siraj, Afra Alomgir, and Haochen Yu (https://github.com/tanwarsi/perfectDates) as part of the course CHL7001H: Statistical Programming and Computation for Health Data by Aya Mitani at the University of Toronto, in 2026.

