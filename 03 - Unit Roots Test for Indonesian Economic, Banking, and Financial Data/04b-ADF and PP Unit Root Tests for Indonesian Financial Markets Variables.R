## Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Unit Root Tests for Indonesian Financial Markets Variables
# This R code file demonstrates how to estimate ADF and PP Unit Root Tests Routine by implementing R programming language
# Time Series datasets for Indonesian Financial Markets Variables, encompassing Foreign Exchange, Bonds, and Stocks Markets are utilized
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
id_finance_markets <- read_excel(
  path = "Clean Data/cleansed_financial markets.xlsx",
  sheet = "Sheet1"
)

## Assess data structure
str(id_finance_markets)

## Convert both date and monthly_date columns into appropriate format
id_finance_markets <- id_finance_markets %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Re-check data structure to ascertain both date and monthly_date format are already altered
str(id_finance_markets)

## Define variables based on id_finance_markets dataframe
vars <- c(
  "ID1YT", "ID5YT", "ID10YT",
  "lnUSDIDR", "lnEURIDR", "lnCHFIDR",
  "lnJKSE", "lnJKFIN"
)

## Create 1st Difference dataframe, containing all variables within default dataset
id_financemark_diff <- id_finance_markets %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dID1YT":"dlnJKFIN"
  )

## View 1st difference dataframe
id_financemark_diff

## Perform Unit Root Tests with both ADF and PP Estimations
# Level test for Indonesian 1-Year Government Bonds Yield (ID1YT)
adf_level_id1yt <- ur.df(
  y = id_finance_markets$ID1YT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_id1yt_trend <- ur.df(
  y = id_finance_markets$ID1YT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_id1yt <- ur.pp(
  x = id_finance_markets$ID1YT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_id1yt_trend <- ur.pp(
  x = id_finance_markets$ID1YT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesian Government 1-Year Bonds Yield (ID1YT)
adf_diff_id1yt <- ur.df(
  y = id_financemark_diff$dID1YT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_id1yt_trend <- ur.df(
  y = id_financemark_diff$dID1YT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_id1yt <- ur.pp(
  x = id_financemark_diff$dID1YT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_id1yt_trend <- ur.pp(
  x = id_financemark_diff$dID1YT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesian Government 1-Year Bonds Yield
summary(adf_level_id1yt)
summary(adf_level_id1yt_trend)
summary(pp_level_id1yt)
summary(pp_level_id1yt_trend)
summary(adf_diff_id1yt)
summary(adf_diff_id1yt_trend)
summary(pp_diff_id1yt)
summary(pp_diff_id1yt_trend)

# Level test for Indonesian 10-Year Government Bonds Yield (ID10YT)
adf_level_id10yt <- ur.df(
  y = id_finance_markets$ID10YT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_id10yt_trend <- ur.df(
  y = id_finance_markets$ID10YT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_id10yt <- ur.pp(
  x = id_finance_markets$ID10YT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_id10yt_trend <- ur.pp(
  x = id_finance_markets$ID10YT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesian Government 10-Year Bonds Yield (ID10YT)
adf_diff_id10yt <- ur.df(
  y = id_financemark_diff$dID10YT,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_id10yt_trend <- ur.df(
  y = id_financemark_diff$dID10YT,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_id10yt <- ur.pp(
  x = id_financemark_diff$dID10YT,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_id10yt_trend <- ur.pp(
  x = id_financemark_diff$dID10YT,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesian Government 10-Year Bonds Yield
summary(adf_level_id10yt)
summary(adf_level_id10yt_trend)
summary(pp_level_id10yt)
summary(pp_level_id10yt_trend)
summary(adf_diff_id10yt)
summary(adf_diff_id10yt_trend)
summary(pp_diff_id10yt)
summary(pp_diff_id10yt_trend)

# Level test for USD/IDR Exchange Rate
adf_level_usdidr <- ur.df(
  y = id_finance_markets$lnUSDIDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_usdidr_trend <- ur.df(
  y = id_finance_markets$lnUSDIDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_usdidr <- ur.pp(
  x = id_finance_markets$lnUSDIDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_usdidr_trend <- ur.pp(
  x = id_finance_markets$lnUSDIDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for USD/IDR Exchange Rate
adf_diff_usdidr <- ur.df(
  y = id_financemark_diff$dlnUSDIDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_usdidr_trend <- ur.df(
  y = id_financemark_diff$dlnUSDIDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_usdidr <- ur.pp(
  x = id_financemark_diff$dlnUSDIDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_usdidr_trend <- ur.pp(
  x = id_financemark_diff$dlnUSDIDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for USD/IDR Exchange Rate
summary(adf_level_usdidr)
summary(adf_level_usdidr_trend)
summary(pp_level_usdidr)
summary(pp_level_usdidr_trend)
summary(adf_diff_usdidr)
summary(adf_diff_usdidr_trend)
summary(pp_diff_usdidr)
summary(pp_diff_usdidr_trend)

# Level test for CHF/IDR Exchange Rate
adf_level_chfidr <- ur.df(
  y = id_finance_markets$lnCHFIDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_chfidr_trend <- ur.df(
  y = id_finance_markets$lnCHFIDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_chfidr <- ur.pp(
  x = id_finance_markets$lnCHFIDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_chfidr_trend <- ur.pp(
  x = id_finance_markets$lnCHFIDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for CHF/IDR Exchange Rate
adf_diff_chfidr <- ur.df(
  y = id_financemark_diff$dlnCHFIDR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_chfidr_trend <- ur.df(
  y = id_financemark_diff$dlnCHFIDR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_chfidr <- ur.pp(
  x = id_financemark_diff$dlnCHFIDR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_chfidr_trend <- ur.pp(
  x = id_financemark_diff$dlnCHFIDR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for CHF/IDR Exchange Rate
summary(adf_level_chfidr)
summary(adf_level_chfidr_trend)
summary(pp_level_chfidr)
summary(pp_level_chfidr_trend)
summary(adf_diff_chfidr)
summary(adf_diff_chfidr_trend)
summary(pp_diff_chfidr)
summary(pp_diff_chfidr_trend)

# Level test for Jakarta Stock Exchange (JKSE) Overall Index
adf_level_jkse <- ur.df(
  y = id_finance_markets$lnJKSE,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_jkse_trend <- ur.df(
  y = id_finance_markets$lnJKSE,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_jkse <- ur.pp(
  x = id_finance_markets$lnJKSE,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_jkse_trend <- ur.pp(
  x = id_finance_markets$lnJKSE,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Jakarta Stock Exchange (JKSE) Overall Index
adf_diff_jkse <- ur.df(
  y = id_financemark_diff$dlnJKSE,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_jkse_trend <- ur.df(
  y = id_financemark_diff$dlnJKSE,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_jkse <- ur.pp(
  x = id_financemark_diff$dlnJKSE,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_jkse_trend <- ur.pp(
  x = id_financemark_diff$dlnJKSE,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Jakarta Stock Exchange (JKSE) Overall Index
summary(adf_level_jkse)
summary(adf_level_jkse_trend)
summary(pp_level_jkse)
summary(pp_level_jkse_trend)
summary(adf_diff_jkse)
summary(adf_diff_jkse_trend)
summary(pp_diff_jkse)
summary(pp_diff_jkse_trend)

# Level test for Jakarta Stock Exchange Financials Index (JKFIN)
adf_level_jkfin <- ur.df(
  y = id_finance_markets$lnJKFIN,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_jkfin_trend <- ur.df(
  y = id_finance_markets$lnJKFIN,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_jkfin <- ur.pp(
  x = id_finance_markets$lnJKFIN,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_jkfin_trend <- ur.pp(
  x = id_finance_markets$lnJKFIN,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Jakarta Stock Exchange Financials Index (JKFIN)
adf_diff_jkfin <- ur.df(
  y = id_financemark_diff$dlnJKFIN,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_jkfin_trend <- ur.df(
  y = id_financemark_diff$dlnJKFIN,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_jkfin <- ur.pp(
  x = id_financemark_diff$dlnJKFIN,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_jkfin_trend <- ur.pp(
  x = id_financemark_diff$dlnJKFIN,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Jakarta Stock Exchange Financials Index (JKFIN)
summary(adf_level_jkfin)
summary(adf_level_jkfin_trend)
summary(pp_level_jkfin)
summary(pp_level_jkfin_trend)
summary(adf_diff_jkfin)
summary(adf_diff_jkfin_trend)
summary(pp_diff_jkfin)
summary(pp_diff_jkfin_trend)
