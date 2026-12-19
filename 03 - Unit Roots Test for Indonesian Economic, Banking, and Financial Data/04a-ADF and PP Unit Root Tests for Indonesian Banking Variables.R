## Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Unit Root Tests for Indonesian Banking Data
# This R code file presents how to estimate ADF and PP Unit Root Test Routine by implementing R programming language
# It exploits Time Series data of Indonesian Banking variables, covering January 2009 until June 2026 and
# urca packages that is designated to perform time series analysis routine, including Unit Roots test

# Disclaimer:
# To optimize the number of rows, authors will only perform unit roo tests at the maximum of 5 variables
# Thus providing the essence of executing unit root test by using R Programming Language

## Load all packages
library(readxl)
library(dplyr)
library(urca)
library(tidyr)
library(zoo)
library(gt)

## Perform data importing process
id_banking <- read_excel(
  path = "Clean Data/cleansed_banking.xlsx",
  sheet = "Sheet1"
)

## Assess data structure
str(id_banking)

## Convert both date and monthly_date columns into appropriate format
id_banking <- id_banking %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Re-check data structure to ascertain both date and monthly_date format are already altered
str(id_banking)

## Define variables based on id_banking dataframe
vars <- c(
  "ROA", "NPL", "LDR", 
  "CAR", "BOPO", "NIM", 
  "lnASSET", "lnBCRDT", "lnDPK"
)

## Create 1st Difference dataframe, containing all variables within default dataset
id_banking_1stdiff <- id_banking %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>% 
  drop_na() %>%
  select(
    date, monthly_date, "dROA":"dlnDPK"
  )

## View 1st difference dataframe
id_banking_1stdiff

## Begin Unit Root Tests with both ADF and PP Approaches with Level Dataframe
# Level test for Return on Assets (ROA)
adf_lvl_roa <- ur.df(
  y = id_banking$ROA,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
) # ADF test with intercept only model

adf_lvl_roa_trend <- ur.df(
  y = id_banking$ROA,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
) # ADF test with intercept and trend model

pp_lvl_roa <- ur.pp(
  x = id_banking$ROA,
  type = "Z-tau",
  model = "constant",
  lags = "short"
) # PP test with intercept only model

pp_lvl_roa_trend <- ur.pp(
  x = id_banking$ROA,
  type = "Z-tau",
  model = "trend",
  lags = "short"
) # PP test with intercept and trend model

# 1st Difference test for Return on Assets (ROA)
adf_diff_roa <- ur.df(
  y = id_banking_1stdiff$dROA,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_roa_trend <- ur.df(
  y = id_banking_1stdiff$dROA,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_roa <- ur.pp(
  x = id_banking_1stdiff$dROA,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_roa_trend <- ur.pp(
  x = id_banking_1stdiff$dROA,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the result for Return On Assets (ROA)
summary(adf_lvl_roa)
summary(adf_lvl_roa_trend)
summary(pp_lvl_roa)
summary(pp_lvl_roa_trend)
summary(adf_diff_roa)
summary(adf_diff_roa_trend)
summary(pp_diff_roa)
summary(pp_diff_roa_trend)

# Level test for Non Performing Loan (NPL) Ratio
adf_lvl_npl <- ur.df(
  y = id_banking$NPL,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_lvl_npl_trend <- ur.df(
  y = id_banking$NPL,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_lvl_npl <- ur.pp(
  x = id_banking$NPL,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_lvl_npl_trend <- ur.pp(
  x = id_banking$NPL,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Non Performing Loan (NPL) Ratio
adf_diff_npl <- ur.df(
  y = id_banking_1stdiff$dNPL,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_npl_trend <- ur.df(
  y = id_banking_1stdiff$dNPL,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_npl <- ur.pp(
  x = id_banking_1stdiff$dNPL,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_npl_trend <- ur.pp(
  x = id_banking_1stdiff$dNPL,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the result for Non Performing Loan (NPL) Ratio
summary(adf_lvl_npl)
summary(adf_lvl_npl_trend)
summary(pp_lvl_npl)
summary(pp_lvl_npl_trend)
summary(adf_diff_npl)
summary(adf_diff_npl_trend)
summary(pp_diff_npl)
summary(pp_diff_npl_trend)

# Level test for Loan-to-Deposit Ratio (LDR)
adf_lvl_ldr <- ur.df(
  y = id_banking$LDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_lvl_ldr_trend <- ur.df(
  y = id_banking$LDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_lvl_ldr <- ur.pp(
  x = id_banking$LDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_lvl_ldr_trend <- ur.pp(
  x = id_banking$LDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Non Performing Loan (NPL) Ratio
adf_diff_ldr <- ur.df(
  y = id_banking_1stdiff$dLDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_ldr_trend <- ur.df(
  y = id_banking_1stdiff$dLDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_ldr <- ur.pp(
  x = id_banking_1stdiff$dLDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_ldr_trend <- ur.pp(
  x = id_banking_1stdiff$dLDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the result for Loan-to-Deposit Ratio (LDR)
summary(adf_lvl_ldr)
summary(adf_lvl_ldr_trend)
summary(pp_lvl_ldr)
summary(pp_lvl_ldr_trend)
summary(adf_diff_ldr)
summary(adf_diff_ldr_trend)
summary(pp_diff_ldr)
summary(pp_diff_ldr_trend)

# Level test for Total Banks Assets
adf_lvl_asset <- ur.df(
  y = id_banking$lnASSET,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_lvl_asset_trend <- ur.df(
  y = id_banking$lnASSET,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_lvl_asset <- ur.pp(
  x = id_banking$lnASSET,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_lvl_asset_trend <- ur.pp(
  x = id_banking$lnASSET,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Total Banks Assets
adf_diff_asset <- ur.df(
  y = id_banking_1stdiff$dlnASSET,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_asset_trend <- ur.df(
  y = id_banking_1stdiff$dlnASSET,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_asset <- ur.pp(
  x = id_banking_1stdiff$dlnASSET,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_asset_trend <- ur.pp(
  x = id_banking_1stdiff$dlnASSET,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the result for Total Banks Assets
summary(adf_lvl_asset)
summary(adf_lvl_asset_trend)
summary(pp_lvl_asset)
summary(pp_lvl_asset_trend)
summary(adf_diff_asset)
summary(adf_diff_asset_trend)
summary(pp_diff_asset)
summary(pp_diff_asset_trend)

# Level test for Total Banks Third-Party Fund
adf_lvl_tpfund <- ur.df(
  y = id_banking$lnDPK,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_lvl_tpfund_trend <- ur.df(
  y = id_banking$lnDPK,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_lvl_tpfund <- ur.pp(
  x = id_banking$lnDPK,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_lvl_tpfund_trend <- ur.pp(
  x = id_banking$lnDPK,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Total Banks Third-Party Fund
adf_diff_tpfund <- ur.df(
  y = id_banking_1stdiff$dlnDPK,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_tpfund_trend <- ur.df(
  y = id_banking_1stdiff$dlnDPK,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_tpfund <- ur.pp(
  x = id_banking_1stdiff$dlnDPK,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_tpfund_trend <- ur.pp(
  x = id_banking_1stdiff$dlnDPK,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the result for Total Banks Third-Party Fund
summary(adf_lvl_tpfund)
summary(adf_lvl_tpfund_trend)
summary(pp_lvl_tpfund)
summary(pp_lvl_tpfund_trend)
summary(adf_diff_tpfund)
summary(adf_diff_tpfund_trend)
summary(pp_diff_tpfund)
summary(pp_diff_tpfund_trend)
