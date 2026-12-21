## Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Unit Root Tests for Indonesian Monetary Variables
# This R code file demonstrates how to estimate ADF and PP Unit Root Tests Routine by implementing R programming language
# Time Series datasets for Indonesian Monetary Variables, namely Money Supply and Total Monetary Operation Values
# over the period of January 2010 until June 2026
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
id_monetary <- read_excel(
  path = "Clean Data/cleansed_monetary.xlsx",
  sheet = "Sheet1"
)

## Assess data structure
str(id_monetary)

## Convert both date and monthly_date columns into appropriate format
id_monetary <- id_monetary %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Re-check data structure to ascertain both date and monthly_date format are already altered
str(id_monetary)

## Define variables based on id_monetary dataframe
vars <- c(
  "lnM0", "lnM1", "lnM2",
  "lnCMNOPR", "lnSMNOPR"
)

## Create 1st Difference dataframe, containing all variables within default dataset
id_monetary_diff <- id_monetary %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dlnM0": "dlnSMNOPR"
  )

## View 1st difference dataframe
id_monetary_diff

## Perform Unit Root Tests with both ADF and PP Estimations
# Level test for Indonesia's Monetary Base (M0) Supply
adf_level_m0 <- ur.df(
  y = id_monetary$lnM0,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_m0_trend <- ur.df(
  y = id_monetary$lnM0,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_m0 <- ur.pp(
  x = id_monetary$lnM0,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_m0_trend <- ur.pp(
  x = id_monetary$lnM0,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Monetary Base (M0) Money Supply
adf_diff_m0 <- ur.df(
  y = id_monetary_diff$dlnM0,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_m0_trend <- ur.df(
  y = id_monetary_diff$dlnM0,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_m0 <- ur.pp(
  x = id_monetary_diff$dlnM0,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_m0_trend <- ur.pp(
  x = id_monetary_diff$dlnM0,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Monetary Base (M0) Money Supply
summary(adf_level_m0)
summary(adf_level_m0_trend)
summary(pp_level_m0)
summary(pp_level_m0_trend)
summary(adf_diff_m0)
summary(adf_diff_m0_trend)
summary(pp_diff_m0)
summary(pp_diff_m0_trend)

# Level test for Indonesia's Narrow Money Supply (M1)
adf_level_m1 <- ur.df(
  y = id_monetary$lnM1,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_m1_trend <- ur.df(
  y = id_monetary$lnM1,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_m1 <- ur.pp(
  x = id_monetary$lnM1,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_m1_trend <- ur.pp(
  x = id_monetary$lnM1,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia Narrow Money Supply (M1)
adf_diff_m1 <- ur.df(
  y = id_monetary_diff$dlnM1,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_m1_trend <- ur.df(
  y = id_monetary_diff$dlnM1,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_m1 <- ur.pp(
  x = id_monetary_diff$dlnM1,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_m1_trend <- ur.pp(
  x = id_monetary_diff$dlnM1,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Narrow Money Supply (M1)
summary(adf_level_m1)
summary(adf_level_m1_trend)
summary(pp_level_m1)
summary(pp_level_m1_trend)
summary(adf_diff_m1)
summary(adf_diff_m1_trend)
summary(pp_diff_m1)
summary(pp_diff_m1_trend)

# Level test for Indonesia's Broad Money Supply (M2)
adf_level_m2 <- ur.df(
  y = id_monetary$lnM2,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_m2_trend <- ur.df(
  y = id_monetary$lnM2,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_m2 <- ur.pp(
  x = id_monetary$lnM2,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_m2_trend <- ur.pp(
  x = id_monetary$lnM2,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia Broad Money Supply (M2)
adf_diff_m2 <- ur.df(
  y = id_monetary_diff$dlnM2,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_m2_trend <- ur.df(
  y = id_monetary_diff$dlnM2,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_m2 <- ur.pp(
  x = id_monetary_diff$dlnM2,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_m2_trend <- ur.pp(
  x = id_monetary_diff$dlnM2,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Broad Money Supply (M2)
summary(adf_level_m2)
summary(adf_level_m2_trend)
summary(pp_level_m2)
summary(pp_level_m2_trend)
summary(adf_diff_m2)
summary(adf_diff_m2_trend)
summary(pp_diff_m2)
summary(pp_diff_m2_trend)

# Level test for Indonesia's Conventional Monetary Operations Total Transactions
adf_level_cmnopr <- ur.df(
  y = id_monetary$lnCMNOPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_cmnopr_trend <- ur.df(
  y = id_monetary$lnCMNOPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_cmnopr <- ur.pp(
  x = id_monetary$lnCMNOPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_cmnopr_trend <- ur.pp(
  x = id_monetary$lnCMNOPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia Conventional Monetary Operations Total Transactions
adf_diff_cmnopr <- ur.df(
  y = id_monetary_diff$dlnCMNOPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_cmnopr_trend <- ur.df(
  y = id_monetary_diff$dlnCMNOPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_cmnopr <- ur.pp(
  x = id_monetary_diff$dlnCMNOPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_cmnopr_trend <- ur.pp(
  x = id_monetary_diff$dlnCMNOPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Conventional Monetary Operations Total Transactions
summary(adf_level_cmnopr)
summary(adf_level_cmnopr_trend)
summary(pp_level_cmnopr)
summary(pp_level_cmnopr_trend)
summary(adf_diff_cmnopr)
summary(adf_diff_cmnopr_trend)
summary(pp_diff_cmnopr)
summary(pp_diff_cmnopr_trend)

# Level test for Indonesia's Sharia Monetary Operations Total Transactions
adf_level_smnopr <- ur.df(
  y = id_monetary$lnSMNOPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_smnopr_trend <- ur.df(
  y = id_monetary$lnSMNOPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_smnopr <- ur.pp(
  x = id_monetary$lnSMNOPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_smnopr_trend <- ur.pp(
  x = id_monetary$lnSMNOPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia Sharia Monetary Operations Total Transactions
adf_diff_smnopr <- ur.df(
  y = id_monetary_diff$dlnSMNOPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_smnopr_trend <- ur.df(
  y = id_monetary_diff$dlnSMNOPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_smnopr <- ur.pp(
  x = id_monetary_diff$dlnSMNOPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_smnopr_trend <- ur.pp(
  x = id_monetary_diff$dlnSMNOPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Sharia Monetary Operations Total Transactions
summary(adf_level_smnopr)
summary(adf_level_smnopr_trend)
summary(pp_level_smnopr)
summary(pp_level_smnopr_trend)
summary(adf_diff_smnopr)
summary(adf_diff_smnopr_trend)
summary(pp_diff_smnopr)
summary(pp_diff_smnopr_trend)
