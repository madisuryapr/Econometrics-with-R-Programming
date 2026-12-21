## Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Unit Root Tests for Indonesian Payment Systems Variables
# This R code file demonstrates how to estimate ADF and PP Unit Root Tests Routine by implementing R programming language
# Time Series datasets for Indonesian Payment Systems Variables, Of which encompass Debit Cards, Credit Cards, and BI-RTGS System
# over the period of January 2009 until June 2026
# I estimate this routine using urca package that is designated for performing time series analysis, of which includes Unit Root Test

# Disclaimer:
# To optimize the number of rows, authors will only perform unit root tests at maximum of 5/6 variables
# Thus providing the essence of executing unit root test by using R Programming Language

## Load all packages
library(readxl)
library(dplyr)
library(urca)
library(tidyr)
library(zoo)

## Perform data importing process
id_payments <- read_excel(
  path = "Clean Data/cleansed_payment systems.xlsx",
  sheet = "Sheet1"
)

## Assess data structure
str(id_payments)

## Convert both date and monthly_date columns into appropriate format
id_payments <- id_payments %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Re-check data structure to ascertain both date and monthly_date format are already altered
str(id_monetary)

## Define variables based on id_paymeents dataframe
vars <- c(
  "lnNDEBIT", "lnNCREDIT", "lnNEMONEY", "lnNSKNBI",
  "lnNBIRTGS", "lnVDEBIT", "lnVCREDIT", "lnVEMONEY",
  "lnVSKNBI", "lnVBIRTGS"
)

## Create 1st Difference dataframe, containing all variables within default dataset
id_payments_diff <- id_payments %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dlnNDEBIT":"dlnVBIRTGS"
  )

## View 1st difference dataframe
id_payments_diff

## Perfor Unit Root Tests with Both ADF and PP Estimations
# Level test for Indonesia's Debit Cards Transactions Value
adf_level_ndebit <- ur.df(
  y = id_payments$lnNDEBIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_ndebit_trend <- ur.df(
  y = id_payments$lnNDEBIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_ndebit <- ur.pp(
  x = id_payments$lnNDEBIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_ndebit_trend <- ur.pp(
  x = id_payments$lnNDEBIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Debit Cards Transactions Value
adf_diff_ndebit <- ur.df(
  y = id_payments_diff$dlnNDEBIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_ndebit_trend <- ur.df(
  y = id_payments_diff$dlnNDEBIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_ndebit <- ur.pp(
  x = id_payments_diff$dlnNDEBIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_ndebit_trend <- ur.pp(
  x = id_payments_diff$dlnNDEBIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Debit Cards Transactions Value
summary(adf_level_ndebit)
summary(adf_level_ndebit_trend)
summary(pp_level_ndebit)
summary(pp_level_ndebit_trend)
summary(adf_diff_ndebit)
summary(adf_diff_ndebit_trend)
summary(pp_diff_ndebit)
summary(pp_diff_ndebit_trend)

# Level test for Indonesia's Debit Cards Transactions Volume
adf_level_vdebit <- ur.df(
  y = id_payments$lnVDEBIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_vdebit_trend <- ur.df(
  y = id_payments$lnVDEBIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_vdebit <- ur.pp(
  x = id_payments$lnVDEBIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_vdebit_trend <- ur.pp(
  x = id_payments$lnVDEBIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Debit Cards Transactions Volume
adf_diff_vdebit <- ur.df(
  y = id_payments_diff$dlnVDEBIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_vdebit_trend <- ur.df(
  y = id_payments_diff$dlnVDEBIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_vdebit <- ur.pp(
  x = id_payments_diff$dlnVDEBIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_vdebit_trend <- ur.pp(
  x = id_payments_diff$dlnVDEBIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Debit Cards Transactions Volume
summary(adf_level_vdebit)
summary(adf_level_vdebit_trend)
summary(pp_level_vdebit)
summary(pp_level_vdebit_trend)
summary(adf_diff_vdebit)
summary(adf_diff_vdebit_trend)
summary(pp_diff_vdebit)
summary(pp_diff_vdebit_trend)

# Level test for Indonesia's Credit Cards Transactions Value
adf_level_ncredit <- ur.df(
  y = id_payments$lnNCREDIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_ncredit_trend <- ur.df(
  y = id_payments$lnNCREDIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_ncredit <- ur.pp(
  x = id_payments$lnNCREDIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_ncredit_trend <- ur.pp(
  x = id_payments$lnNCREDIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Credit Cards Transactions Value
adf_diff_ncredit <- ur.df(
  y = id_payments_diff$dlnNCREDIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_ncredit_trend <- ur.df(
  y = id_payments_diff$dlnNCREDIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_ncredit <- ur.pp(
  x = id_payments_diff$dlnNCREDIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_ncredit_trend <- ur.pp(
  x = id_payments_diff$dlnNCREDIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Credit Cards Transactions Value
summary(adf_level_ncredit)
summary(adf_level_ncredit_trend)
summary(pp_level_ncredit)
summary(pp_level_ncredit_trend)
summary(adf_diff_ncredit)
summary(adf_diff_ncredit_trend)
summary(pp_diff_ncredit)
summary(pp_diff_ncredit_trend)

# Level test for Indonesia's Credit Cards Transactions Volume
adf_level_vcredit <- ur.df(
  y = id_payments$lnVCREDIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_vcredit_trend <- ur.df(
  y = id_payments$lnVCREDIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_vcredit <- ur.pp(
  x = id_payments$lnVCREDIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_vcredit_trend <- ur.pp(
  x = id_payments$lnVCREDIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Credit Cards Transactions Volume
adf_diff_vcredit <- ur.df(
  y = id_payments_diff$dlnVCREDIT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_vcredit_trend <- ur.df(
  y = id_payments_diff$dlnVCREDIT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_vcredit <- ur.pp(
  x = id_payments_diff$dlnVCREDIT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_vcredit_trend <- ur.pp(
  x = id_payments_diff$dlnVCREDIT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Credit Cards Transactions Volume
summary(adf_level_vcredit)
summary(adf_level_vcredit_trend)
summary(pp_level_vcredit)
summary(pp_level_vcredit_trend)
summary(adf_diff_vcredit)
summary(adf_diff_vcredit_trend)
summary(pp_diff_vcredit)
summary(pp_diff_vcredit_trend)

# Level test for Indonesia's BI-RTGS System Transactions Value
adf_level_nbirtgs <- ur.df(
  y = id_payments$lnNBIRTGS,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_nbirtgs_trend <- ur.df(
  y = id_payments$lnNBIRTGS,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_nbirtgs <- ur.pp(
  x = id_payments$lnNBIRTGS,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_nbirtgs_trend <- ur.pp(
  x = id_payments$lnNBIRTGS,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's BI-RTGS System Transactions Value
adf_diff_nbirtgs <- ur.df(
  y = id_payments_diff$dlnNBIRTGS,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_nbirtgs_trend <- ur.df(
  y = id_payments_diff$dlnNBIRTGS,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_nbirtgs <- ur.pp(
  x = id_payments_diff$dlnNBIRTGS,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_nbirtgs_trend <- ur.pp(
  x = id_payments_diff$dlnNBIRTGS,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's BI-RTGS System Transactions Value
summary(adf_level_nbirtgs)
summary(adf_level_nbirtgs_trend)
summary(pp_level_nbirtgs)
summary(pp_level_nbirtgs_trend)
summary(adf_diff_nbirtgs)
summary(adf_diff_nbirtgs_trend)
summary(pp_diff_nbirtgs)
summary(pp_diff_nbirtgs_trend)

# Level test for Indonesia's BI-RTGS System Transactions Volume
adf_level_vbirtgs <- ur.df(
  y = id_payments$lnVBIRTGS,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_vbirtgs_trend <- ur.df(
  y = id_payments$lnVBIRTGS,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_vbirtgs <- ur.pp(
  x = id_payments$lnVBIRTGS,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_vbirtgs_trend <- ur.pp(
  x = id_payments$lnVBIRTGS,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's BI-RTGS System Transactions Volume
adf_diff_vbirtgs <- ur.df(
  y = id_payments_diff$dlnVBIRTGS,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_vbirtgs_trend <- ur.df(
  y = id_payments_diff$dlnVBIRTGS,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_vbirtgs <- ur.pp(
  x = id_payments_diff$dlnVBIRTGS,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_vbirtgs_trend <- ur.pp(
  x = id_payments_diff$dlnVBIRTGS,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's BI-RTGS System Transactions Volume
summary(adf_level_vbirtgs)
summary(adf_level_vbirtgs_trend)
summary(pp_level_vbirtgs)
summary(pp_level_vbirtgs_trend)
summary(adf_diff_vbirtgs)
summary(adf_diff_vbirtgs_trend)
summary(pp_diff_vbirtgs)
summary(pp_diff_vbirtgs_trend)
