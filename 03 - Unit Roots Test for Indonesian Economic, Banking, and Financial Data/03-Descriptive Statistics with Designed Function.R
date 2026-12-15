## DESCRIPTIVE STATISTICS WITH DESIGNED FUNCTION USING R PROGRAMMING LANGUAGE
# This code file presents and demonstrates how to create descriptive statistics tables
# by implementing self-designed function using corresponding R packages, gt for instance
# in order to examine statistical features of all variables within this project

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

## Create a designated variables' Labels for all dataframe
# Banking Variables
banking_label <- c(
  "ROA"     = "Return On Assets (ROA)",
  "NPL"     = "Non-Performing Loan (NPL) Ratio",
  "LDR"     = "Loan-to-Deposit Ratio (LDR)",
  "CAR"     = "Capital Adequacy Ratio (CAR)",
  "BOPO"    = "Operating Expenses to Operating Income",
  "NIM"     = "Net Interest Margin (NIM)",
  "lnASSET" = "Total Banks Assets",
  "lnBCRDT" = "Total Banks Credit",
  "lnDPK"   = "Total Banks Third-Party Fund"
)

# Financial Markets Variables
finmarkets_label <- c(
  "ID1YT"     = "Indonesia 1-Year Government Bonds Yield",
  "ID5YT"     = "Indonesia 5-Year Government Bonds Yield",
  "ID10YT"    = "Indonesia 10-Year Government Bonds Yield",
  "lnUSDIDR"  = "USD/IDR Exchange Rate",
  "lnEURIDR"  = "EUR/IDR Exchange Rate",
  "lnCHFIDR"  = "CHF/IDR Exchange Rate",
  "lnJKSE"    = "Jakarta Stock Exchange (IDX) Overall Index (IHSG)",
  "lnJKFIN"   = "Jakarta Stock Exchange (IDX) Financials Index"
)

# Macroeconomic Variables
macroeconomic_label <- c(
  "INF"    = "Inflation Rate",
  "lnIPI"  = "Industrial Production Index (IPI)",
  "lnCPI"  = "Consumer Price Index (CPI)",
  "lnCCI"  = "Consumer Confidence Index (CCI)",
  "lnRSI"  = "Retail Sales Index (RSI)",
  "lnEXPR" = "Export Value",
  "lnIMPR" = "Import Value"     
)

# Monetary Variables
monetary_label <- c(
  "lnM0"     = "Base Money (M0) Monetary Aggregates",
  "lnM1"     = "Narrow Money (M1) Monetary Aggregates",
  "lnM2"     = "Broad Money (M2) Monetary Aggregates",
  "lnCMNOPR" = "Total Conventional Monetary Operations",
  "lnSMNOPR" = "Total Sharia Monetary Operations"
)

# Payment System Variables
paymentsys_label <- c(
  "lnNDEBIT"   = "Debit Cards Transactions Value",
  "lnNCREDIT"  = "Credit Cards Transactions Value",
  "lnNEMONEY"  = "Electronic Money Transactions Value",
  "lnNSKNBI"   = "SKNBI System Transactions Value",
  "lnNBIRTGS"  = "BI-RTGS System Trasactions Value",
  "lnVDEBIT"   = "Debit Cards Transactions Volume",
  "lnVCREDIT"  = "Credit Cards Transactions Volume",
  "lnVEMONEY"  = "Electronic Money Transactions Volume",
  "lnVSKNBI"   = "SKNBI System Transactions Volume",
  "lnVBIRTGS"  = "BI-RTGS System Transactions Volume"    
)

## Create a function to devise Descriptive Statistics Table
create_descriptive_table <- function(
  df,
  vars = NULL,
  var_labels = NULL,
  title,
  subtitle,
  data_source,
  notes = NULL,
  decimals = 3
) {
  # 1. Select variables (defaults to all numeric columns if vars is NULL)
  df_sub <- if (is.null(vars)) {
    df %>%
      select(where(is.numeric))
  } else {
    df %>%
      select({{ vars }})
  }

  # 2. Compute descriptive statistics and reshape dataframe
  stats_table <- df_sub %>%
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
      )
  
  # 3. Apply custom variable labels if provided (namely character vector)
  if (!is.null(var_labels)) {
    stats_table <- stats_table %>%
      mutate(
        Variables = recode(Variables, !!!var_labels)
      )
  }

  # 4. Construct dynamic source note
  note_lines <- c(
    paste0("**Data Source:** ", data_source),
    "**Note:**<br>1. P25 and P75  denote 25th and 75th Percentile of data, respectively."
  )
  if (!is.null(notes) && length(notes) > 0) {
    extra_notes <- paste0(
      seq_along(notes) + 1, ". ", notes
    )
    note_lines <- c(note_lines, extra_notes)
  }

  # 5. Render gt table for generating descriptive statistics
  stats_table %>%
    gt() %>%
    opt_table_font(
      list(
        "Times New Roman", "Arial"
      )
    ) %>%
    tab_header(
      title    = md(paste0("**", title, "**")),
      subtitle = md(subtitle)
    ) %>%
    tab_style(
      style     = cell_text(weight = "bold"),
      locations = cells_column_labels(everything())
    ) %>%
    fmt_number(
      columns = c(Mean, SD, P25, Median, P75, Min, Max),
      decimals = decimals
    ) %>%
    tab_source_note(
      source_note = md(
        paste(note_lines, collapse = "<br>")
      )
    )
}

## Generate Desctiptive Statistics Table for all dataframe
## by implementing self-designed function

# Banking Variables
descriptive_banking <- create_descriptive_table(
  df = cleansed_banking,
  var_labels = banking_label,
  title = "Descriptive Statistics for Indonesian Banking Variables",
  subtitle = "Over the Period of January 2009 until June 2026",
  data_source = "Otoritas Jasa Keuangan (OJK)",
  notes = c(
    "Total Banks Assets, Banks Credit, and Banks Third-Party Fund are
    transformed into Natural Logarithm form based on Authors' Computation."
  )
)

# View Descriptive Statistics Table for Indonesian Banking Variables
descriptive_banking

# Financial Markets Variables
descriptive_finmarkets <- create_descriptive_table(
  df = cleansed_finmarkets,
  var_labels = finmarkets_label,
  title = "Descriptive Statistics for Indonesian Financial Markets Variables",
  subtitle = "Over the Period of January 2009 until June 2026",
  data_source = "Investing.com",
  notes = c(
    "Exchange Rate and Stock Markets Variables are transformed into
    Natural Logarithm form based on Authors' Computation",
    "Government Bonds Yield variables are denoted as percentages point"
  )
)

# View Descriptive Statistics Table for Indonesian Financial Markets Variables
descriptive_finmarkets

# Macroeconomic Variables
descriptive_macroeconomic <- create_descriptive_table(
  df = cleansed_macroeconomic,
  var_labels = macroeconomic_label,
  title = "Descriptive Statistics for Indonesian Macroeconomic Variables",
  subtitle = "Over the Period of January 2009 until June 2026",
  data_source = "OECD Data Portal, IMF, Bank Indonesia, Statistics of Indonesia,
  theglobaleconomy.com",
  notes = c(
    "Inflation rate is presented as year-over-year (yoy) growth, whereas the remaining variables 
    are in natural logarithm form based on Authors' Computation"
  )
)

# View Descriptive Statistics Table for Indonesian Macroeconomic Variables
descriptive_macroeconomic

# Monetary Variables
descriptive_monetary <- create_descriptive_table(
  df = cleansed_monetary,
  var_labels = monetary_label,
  title = "Descriptive Statistics for Indonesian Monetary Variables",
  subtitle = "Over the Period of January 2010 until June 2026",
  data_source = "Bank Indonesia",
  notes = c(
    "All variables are presented as Natural Logarithm form based on Authors' 
    Computation"
  )
)

# View Descriptive Statistics Table for Indonesian Monetary Variable
descriptive_monetary

# Payment Systems Variables
descriptive_paymentsys <- create_descriptive_table(
  df = cleansed_paymentsys,
  var_labels = paymentsys_label,
  title = "Descriptive Statistics for Indonesian Payment Systems Variables",
  subtitle = "Over the Period of January 2009 until June 2026",
  data_source = "Bank Indonesia",
  notes = c(
    "All variables are presented in Natural Logarithm form based on Authors' 
    Computation"
  )
)

# View Descriptive Statistics Table for Indonesian Payment System Variables
descriptive_paymentsys
