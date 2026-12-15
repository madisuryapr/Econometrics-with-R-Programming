## DESCRIPTIVE STATISTICS USING R PROGRAMMING LANGUAGE
# This code file presents and demonstrates how to create descriptive statistics tables
# Using corresponding R packages, such as gt in order to examine
# Statistical features of all variables within this project

## Load Library
library(readxl)
library(dplyr)
library(tidyr)
library(gt)
library(zoo)

## Import all datasets
folder_path <- "Clean Data" # Assign folder path

file_list <- list.files( # Assign file lists of all data
  path = folder_path,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

for (file in file_list) {
  var_name <- tools::file_path_sans_ext(
    basename(file)
  )
  assign(
    var_name,
    read_excel(
      file, sheet = "Sheet1",
      na = "N/A"
    )
  )
  message(
    "Successfully Read Excel File for: ",
    var_name
  )
}

## Rename dataframe for readability
cleansed_finmarkets <- `cleansed_financial markets`
cleansed_paymentsys <- `cleansed_payment systems`

## Remove some of dataframes that already altered for its name
rm(
  `cleansed_financial markets`,
  `cleansed_payment systems`
)

## Check data structure
str(cleansed_banking)
str(cleansed_finmarkets)
str(cleansed_macroeconomic)
str(cleansed_monetary)
str(cleansed_paymentsys)

## Convert POSIXct date and monthly_date format into appropriate one
dataframe <- c(
  "cleansed_banking", "cleansed_finmarkets", "cleansed_macroeconomic",
  "cleansed_monetary", "cleansed_paymentsys"
)

for (df in dataframe) {
  data <- get(df)

  data <- data %>%
    mutate(
      date = as.Date(date),
      monthly_date = as.yearmon(monthly_date)
    )
  assign(df, data)
  message(
    "Format conversion success for: ",
    df
  )
}

## Remove "data"
rm(data)

## Perform Creating Desciptive Statistics Tables
# Banking Variables
descriptive_banking <- cleansed_banking %>%
  select(
    "ROA":"lnDPK"
  ) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE),
        P25    = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        P75    = ~quantile(.x, 0.75, na.rm = TRUE),
        Min    = ~min(.x, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to  = c("Variables", ".value"),
    names_sep = "_"
  ) %>%
  mutate(
    Variables = case_match(
      Variables,
      "ROA"     ~ "Return On Assets (ROA)",
      "NPL"     ~ "Non-Performing Loan Ratio (NPL)",
      "LDR"     ~ "Loan-to-Deposit Ratio (LDR)",
      "CAR"     ~ "Capital Adequacy Ratio (CAR)",
      "BOPO"    ~ "Operational Expenses to Operational Revenue (BOPO)",
      "NIM"     ~ "Net Interest Margin (NIM)",
      "lnASSET" ~ "Bank Total Assets",
      "lnBCRDT" ~ "Bank Total Credit",
      "lnDPK"   ~ "Bank Third-Party Fund",
      .default = Variables
    )
  ) %>% 
  gt() %>%
  opt_table_font(
    font = list(
      "Times New Roman", "Arial"
    )
  ) %>%
  tab_header(
    title    = md("**Descriptive Statistics for Indonesian Banking Variables**"),
    subtitle = md("Over the Period of January 2009 until June 2026")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  fmt_number(
    columns = c(Mean, SD, P25, Median, P75, Min, Max),
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = md(
      paste(
        "**Data Source:** Otoritas Jasa Keuangan (OJK) (2026)",
        "**Note:**<br>1. P25 and P75 denote 25th and 75th Percentile of data, respectively",
        "2. Bank Asset, Bank Credit, and Bank Third-Party Fund are transformed into Natural Logarithm 
        form based on Authors' Computation",
        sep = "<br>"
      )
    )
  )

# View Descriptive Statistics Table for Indonesian Banking Variales
descriptive_banking

# Financial Markets Variables
descriptive_finmarkets <- cleansed_finmarkets %>%
  select(
    "ID1YT":"lnJKFIN"
  ) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE),
        P25    = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        P75    = ~quantile(.x, 0.75, na.rm = TRUE),
        Min    = ~min(.x, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to  = c("Variables", ".value"),
    names_sep = "_"
  ) %>%
  mutate(
    Variables = case_match(
      Variables,
      "ID1YT"        ~ "Indonesia 1-Year Government Bonds Yield",
      "ID5YT"        ~ "Indonesia 5-Year Government Bonds Yield",
      "ID10YT"       ~ "Indonesia 10-Year Government Bonds Yield",
      "lnUSDIDR"     ~ "USD/IDR Exchange Rate",
      "lnEURIDR"     ~ "EUR/IDR Exchange Rate",
      "lnCHFIDR"     ~ "CHF/IDR Exchange Rate",
      "lnJKSE"       ~ "Jakarta Stock Exchange (IDX) Overall Index (IHSG)",
      "lnJKFIN"      ~ "Jakarta Stock Exchange (IDX) Financials Index",
      .default = Variables
    )
  ) %>% 
  gt() %>%
  opt_table_font(
    font = list(
      "Times New Roman", "Arial"
    )
  ) %>%
  tab_header(
    title    = md("**Descriptive Statistics for Indonesian Financial Markets Variables**"),
    subtitle = md("Over the Period of January 2009 until June 2026")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  fmt_number(
    columns = c(Mean, SD, P25, Median, P75, Min, Max),
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = md(
      paste(
        "**Data Source:** Investing.com (2026)",
        "**Note:**<br>1. P25 and P75 denote 25th and 75th Percentile of data, respectively",
        "2. Exchange Rate and Stock Markets Variables are transformed into Natural Logarithm 
        form based on Authors' Computation",
        "3. Government Bonds Yield variables are denoted as percentages point",
        sep = "<br>"
      )
    )
  )

# View Descriptive Statistics Table for Indonesian Financial Markets Variales
descriptive_finmarkets

# Macroeconomic Variables
descriptive_macroeconomic <- cleansed_macroeconomic %>%
  select(
    "INF":"lnIMPR"
  ) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE),
        P25    = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        P75    = ~quantile(.x, 0.75, na.rm = TRUE),
        Min    = ~min(.x, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variables", ".value"),
    names_sep = "_"
  ) %>%
  mutate(
    Variables = case_match(
      Variables,
      "INF"    ~ "Inflation Rate",
      "lnIPI"  ~ "Industrial Production Index (IPI)",
      "lnCPI"  ~ "Consumer Price Index (CPI)",
      "lnCCI"  ~ "Consumer Confidence Index (CCI)",
      "lnRSI"  ~ "Retail Sales Index (RSI)",
      "lnEXPR" ~ "Export Value",
      "lnIMPR" ~ "Import Value",
      .default = Variables
    )
  ) %>%
  gt() %>%
  opt_table_font(
    font = list(
      "Times New Roman", "Arial"
    )
  ) %>%
  tab_header(
    title    = md("**Descriptive Statistics for Indonesian Macroeconomic Variables**"),
    subtitle = md("Over the Period of January 2009 until June 2026")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  fmt_number(
    columns = c(Mean, SD, P25, Median, P75, Min, Max),
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = md(
      paste(
        "**Data Source:** OECD Data Portal, IMF, Bank Indonesia, Statistics of Indonesia, 
        theglobaleconomy.com",
        "**Note:**<br>1. P25 and P75 denote 25th and 75th Percentile of data, respectively",
        "2. Inflation Rate is presented as year-over-year (yoy) growth, whereas the remaining variables
        are in natural logarithm form based on Authors' Computation",
        sep = "<br>"
      )
    )
  )

# View Descriptive Statistics Table for Indonesian Macroeconomic Variables
descriptive_macroeconomic

# Monetary Variables
descriptive_monetary <- cleansed_monetary %>%
  select(
    "lnM0":"lnSMNOPR"
  ) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE),
        P25    = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        P75    = ~quantile(.x, 0.75, na.rm = TRUE),
        Min    = ~min(.x, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variables", ".value"),
    names_sep = "_"
  ) %>%
  mutate(
    Variables = case_match(
      Variables,
      "lnM0"     ~ "Base Money (M0) Monetary Aggregates",
      "lnM1"     ~ "Narrow Money (M1) Monetary Aggregates",
      "lnM2"     ~ "Broad Money (M2) Monetary Aggregates",
      "lnCMNOPR" ~ "Total Conventional Monetary Operations",
      "lnSMNOPR" ~ "Total Sharia Monetary Operations",
      .default = Variables
    )
  ) %>%
  gt() %>%
  opt_table_font(
    font = list(
      "Times New Roman", "Arial"
    )
  ) %>%
  tab_header(
    title    = md("**Descriptive Statistics for Indonesian Monetary Variables**"),
    subtitle = md("Over the Period of January 2010 until June 2026")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  fmt_number(
    columns = c(Mean, SD, P25, Median, P75, Min, Max),
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = md(
      paste(
        "**Data Source:** Bank Indonesia",
        "**Note:**<br>1. P25 and P75 denote 25th and 75th Percentile of data, respectively",
        "2. All variables are presented as Natural Logarithm form based on Authors' Computation",
        sep = "<br>"
      )
    )
  )

# View Descriptive Statistics Table for Indonesian Monetary Variables
descriptive_monetary

# Payment System Variables
descriptive_paymentsys <- cleansed_paymentsys %>%
  select(
    "lnNDEBIT":"lnVBIRTGS"
  ) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE),
        P25    = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        P75    = ~quantile(.x, 0.75, na.rm = TRUE),
        Min    = ~min(.x, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to  = c("Variables", ".value"),
    names_sep = "_"
  ) %>%
  mutate(
    Variables = case_match(
      Variables,
      "lnNDEBIT"   ~ "Debit Cards Transactions Value",
      "lnNCREDIT"  ~ "Credit Cards Transactions Value",
      "lnNEMONEY"  ~ "Electronic Money Transactions Value",
      "lnNSKNBI"   ~ "SKNBI System Transactions Value",
      "lnNBIRTGS"  ~ "BI-RTGS System Trasactions Value",
      "lnVDEBIT"   ~ "Debit Cards Transactions Volume",
      "lnVCREDIT"  ~ "Credit Cards Transactions Volume",
      "lnVEMONEY"  ~ "Electronic Money Transactions Volume",
      "lnVSKNBI"   ~ "SKNBI System Transactions Volume",
      "lnVBIRTGS"  ~ "BI-RTGS System Transactions Volume",
      .default = Variables
    )
  ) %>% 
  gt() %>%
  opt_table_font(
    font = list(
      "Times New Roman", "Arial"
    )
  ) %>%
  tab_header(
    title    = md("**Descriptive Statistics for Indonesian Payment Systems Variables**"),
    subtitle = md("Over the Period of January 2009 until June 2026")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  fmt_number(
    columns = c(Mean, SD, P25, Median, P75, Min, Max),
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = md(
      paste(
        "**Data Source:** Bank Indonesia",
        "**Note:**<br>1. P25 and P75 denote 25th and 75th Percentile of data, respectively",
        "2. All variables are presented in Natural Logarithm form based on Authors' Computation",
        sep = "<br>"
      )
    )
  )

# View Descriptive Statistics Table for Indonesian Payment Systems Variables
descriptive_paymentsys
