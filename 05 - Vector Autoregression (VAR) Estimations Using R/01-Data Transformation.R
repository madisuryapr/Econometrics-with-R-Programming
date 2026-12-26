## DATA TRANSFORMATION USING R PROGRAMMING LANGUAGE
# Before Performing All processes regarding VAR Analysis, it is essential to begin with
# Data transformation process by converting several variables into appropriate format.
# Therefore, this R file demonstrate the pre-processing step of Vector Autoregression (VAR) estimation.

## Load all library
library(dplyr)
library(tidyr)
library(readxl)
library(writexl)
library(zoo)

## Import Raw Data
raw_data_var <- read_excel(
  path  =  "00-Raw Data.xlsx",
  sheet = "raw_data",
  na    = "N/A"
)

## Inspect Raw Data Structure
str(raw_data_var)

## Convert Date format and create "monthly_date" column
raw_data_var <- raw_data_var %>%
  mutate(
    date = as.Date(date),
    monthly_date = as.yearmon(date)
  )

## Create a function to perform natural logarithm transformation process for several variables
ln_transformation <- function(
  df,
  exclude = NULL,
  ignore_case = TRUE,
  prefix = "ln",
  keep_original = TRUE
) {
  num_cols <- names(df)[sapply(df, is.numeric)]

  if (!is.null(exclude)) {
    if (ignore_case) {
      exclude_cols <- num_cols[tolower(num_cols) %in% tolower(exclude)]
    } else {
      exclude_cols <- intersect(num_cols, exclude)
    }
    ln_columns <- setdiff(num_cols, exclude_cols)
  } else {
    exclude_cols <- character(0)
    ln_columns <- num_cols
  }

  if (!is.null(exclude)) {
    missing_exclude <- setdiff(
      if (ignore_case) tolower(exclude) else exclude,
      if (ignore_case) tolower(names(df)) else names(df)
    )
    if (length(missing_exclude) > 0) {
      message(
        "Note: Excluded columns not found in this dataset (skipped): ",
        paste(missing_exclude, collapse = ", ")
      )
    } 
  }

  if (length(ln_columns) > 0) {
    has_non_positive <- sapply(df[ln_columns], function(x) any(x <= 0, na.rm = TRUE))
    if (any(has_non_positive)) {
      warning(
        "Non-positive values (<= 0) detected in: ",
        paste(
          names(has_non_positive)[has_non_positive],
          collapse = ", "
        ),
        ". log() will produce -Inf or NaN for those entries."
      )
    }
  }

  if (keep_original) {
    df %>%
      mutate(
        across(
          .cols = all_of(ln_columns),
          .fns = ~log(.x),
          .names = paste0(prefix, "{.col}")
        )
      )
  } else {
    df %>%
      mutate(
        across(
          .cols = all_of(ln_columns),
          .fns = ~ log(x)
        )
      )
  }
}

## Perform natural logarithm transformation based on prior function
clean_data_var <- raw_data_var %>%
  ln_transformation(
    exclude     = c("IPI", "INF", "BIRATE", "ID10GBY"),
    ignore_case = TRUE
  ) %>%
  select(
    date, monthly_date,
    c("IPI", "INF", "BIRATE": "ID10GBY"),
    (-c("M2":"JKSE"))
  ) %>%
  rename(
    "M2"      = "lnM2",
    "BCREDIT" = "lnBCREDIT",
    "EXRATE"  = "lnEXRATE",
    "JKSE"    = "lnJKSE"
  ) %>%
  relocate(
    "M2":"JKSE",
    .after = "INF"
  )

## view cleansed data
clean_data_var

## Save Cleansed data
write_xlsx(
  x = clean_data_var,
  path = "00-Clean Data.xlsx"
)
