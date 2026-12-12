## DATA TRANSFORMATION USING R PROGRAMMING LANGUAGE
# This file main objective is to demonstrate how to transform time series datasets
# Before performing Unit Root tests. Using Indonesian Banking, Financial Markets,
# and Macroeconomic datasets, covering January 2009 until June 2026

## Load all library
library(dplyr)
library(tidyr)
library(readxl)
library(writexl)
library(zoo)

## Assign folder path of all datasets
folder_path = "Raw Data"

## Get a list for all datasets
file_list <- list.files(
  path = folder_path,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

## Read all datasets
for (file in file_list) {
  var_name <- tools::file_path_sans_ext(
    basename(file)
  )
  assign(
    var_name,
    read_excel(
      file, sheet = "data",
      na = "N/A"
    )
  )
  message(
    "File Successfully Read for: ",
    var_name
  )
}

## Check data structure
str(banking)
str(financial_markets)
str(macroeconomic_env)
str(monetary)
str(payment_systems)

## Create a Dataframe list
dataframe <- c(
  "banking", "financial_markets", "macroeconomic_env",
  "monetary", "payment_systems"
)

## Convert the POSIXct format into Date and Create Monthly date using zoo package
for (df in dataframe) {
  data <- get(df)

  data <- data %>%
    mutate(
      date = as.Date(date),
      monthly_date = as.yearmon(date)
    )
  assign(df, data)
  message(
    "Date Conversion and Monthly Date Creation are success for: ",
    df
  )
}

## Remove unnecessary dataframe
rm(data)

## Create a function to perform natural logarithm transformation for some variables
ln_transformation <- function(
  df,
  exclude = NULL,
  ignore_case = TRUE,
  prefix = "ln",
  keep_original = TRUE
) {
  num_cols <- names(df)[sapply(df, is.numeric)] # Identify all numeric columns

  # Match excluded column names (case insensitive by default)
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

  # Warn if any excluded names were not found in this specific dataset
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

  # Safety check for non-positive values (<= 0) among columns to be logged
  if (length(ln_columns) > 0) {
    has_non_positive <- sapply(df[ln_columns], function(x) any(x <= 0, na.rm = TRUE))
    if (any(has_non_positive)) {
      warning(
        "Non-positive values (<= 0) detected in: ",
        paste(names(has_non_positive)[has_non_positive], collapse = ", "),
        ". log() will produce -Inf or NaN for those entries."
      )
    }
  }

  # Apply natural logarithm only to ln_columns
  if (keep_original) {
    df %>%
      mutate(
        across(
          .cols = all_of(ln_columns),
          .fns = ~ log(.x),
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

## Perform Natural Logarithm Data Transformation Process
# banking
banking <- banking %>% ln_transformation(
  exclude = c("NPL", "ROA", "LDR", "CAR", "BOPO", "NIM"),
  ignore_case = TRUE
)

# financial_markets
financial_markets <- financial_markets %>%
  ln_transformation(
    exclude = c("ID1YT", "ID5YT", "ID10YT"),
    ignore_case = TRUE
  )

# macroeconomic_enc
macroeconomic_env <- macroeconomic_env %>%
  ln_transformation(
    exclude = "INF",
    ignore_case = TRUE
  )

# monetary
monetary <- monetary %>%
  ln_transformation(
    exclude = NULL,
    ignore_case = TRUE
  )

# payment_systems
payment_systems <- payment_systems %>%
  ln_transformation(
    exclude = NULL,
    ignore_case = TRUE
  )

## Re-check data structure for all datasets
str(banking)
str(financial_markets)
str(macroeconomic_env)
str(monetary)
str(payment_systems)

## Create Cleansed dataset that will be saved
cleansed_banking <- banking %>%
  select(
    date, monthly_date, (-c("ASSET", "BCRDT", "DPK"))
  )

cleansed_financial_markets <- financial_markets %>%
  select(
    date, monthly_date, (-c("USDIDR", "EURIDR", "CHFIDR",
      "JKSE", "JKFIN"))
  )

cleansed_macroeconomic_env <- macroeconomic_env %>%
  select(
    date, monthly_date, "INF", (-c("IPI", "CPI", "CCI":"IMPR"))
  )

cleansed_monetary <- monetary %>%
  select(
    date, monthly_date, starts_with("ln")
  )

cleansed_payment_systems <- payment_systems %>%
  select(
    date, monthly_date, starts_with("ln")
  )

## Save Cleansed datasets
write_xlsx(cleansed_banking, path = "Clean Data/cleansed_banking.xlsx")
write_xlsx(cleansed_financial_markets, path = "Clean DAta/cleansed_financial markets.xlsx")
write_xlsx(cleansed_macroeconomic_env, path = "Clean Data/cleansed_macroeconomic.xlsx")
write_xlsx(cleansed_monetary, path = "Clean Data/cleansed_monetary.xlsx")
write_xlsx(cleansed_payment_systems, path = "Clean Data/cleansed_payment systems.xlsx")
