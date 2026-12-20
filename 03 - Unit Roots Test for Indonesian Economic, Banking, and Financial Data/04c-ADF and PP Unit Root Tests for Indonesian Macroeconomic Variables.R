## Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Unit Root Tests for Indonesian Macroeconomic Variables
# This R code file demonstrates how to estimate ADF and PP Unit Root Tests Routine by implementing R programming language
# Time Series datasets for Indonesian Macroeconomic Variables, several of which include Inflation and Industrial Production Index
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
id_macroeconomic <- read_excel(
  path = "Clean Data/cleansed_macroeconomic.xlsx",
  sheet = "Sheet1"
)

## Assess data structure
str(id_macroeconomic)

## Convert both date and monthly_date columns into appropriate format
id_macroeconomic <- id_macroeconomic %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Re-check data structure to ascertain both date and monthly_date format are already altered
str(id_macroeconomic)

## Define variables based on id_macroeconomic dataframe
vars <- c(
  "INF", "lnIPI", "lnCPI",
  "lnCCI", "lnRSI", "lnEXPR",
  "lnIMPR"
)

## Create 1st Difference dataframe, containing all variables within default dataset
id_macroeconomic_diff <- id_macroeconomic %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dINF":"dlnIMPR"
  )

## View 1st difference dataframe
id_macroeconomic_diff

## Perform Unit Root Tests with both ADF and PP Estimations
# Level test for Indonesia's Inflation Rate
adf_level_infl <- ur.df(
  y = id_macroeconomic$INF,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_infl_trend <- ur.df(
  y = id_macroeconomic$INF,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_infl <- ur.pp(
  x = id_macroeconomic$INF,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_infl_trend <- ur.pp(
  x = id_macroeconomic$INF,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Inflation Rate
adf_diff_infl <- ur.df(
  y = id_macroeconomic_diff$dINF,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_infl_trend <- ur.df(
  y = id_macroeconomic_diff$dINF,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_infl <- ur.pp(
  x = id_macroeconomic_diff$dINF,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_infl_trend <- ur.pp(
  x = id_macroeconomic_diff$dINF,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Inflation Rate
summary(adf_level_infl)
summary(adf_level_infl_trend)
summary(pp_level_infl)
summary(pp_level_infl_trend)
summary(adf_diff_infl)
summary(adf_diff_infl_trend)
summary(pp_diff_infl)
summary(pp_diff_infl_trend)

# Level test for Indonesia's Industrial Production Index (IPI)
adf_level_ipi <- ur.df(
  y = id_macroeconomic$lnIPI,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_ipi_trend <- ur.df(
  y = id_macroeconomic$lnIPI,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_ipi <- ur.pp(
  x = id_macroeconomic$lnIPI,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_ipi_trend <- ur.pp(
  x = id_macroeconomic$lnIPI,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Industrial Production Index (IPI)
adf_diff_ipi <- ur.df(
  y = id_macroeconomic_diff$dlnIPI,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_ipi_trend <- ur.df(
  y = id_macroeconomic_diff$dlnIPI,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_ipi <- ur.pp(
  x = id_macroeconomic_diff$dlnIPI,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_ipi_trend <- ur.pp(
  x = id_macroeconomic_diff$dlnIPI,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Industrial Production Index (IPI)
summary(adf_level_ipi)
summary(adf_level_ipi_trend)
summary(pp_level_ipi)
summary(pp_level_ipi_trend)
summary(adf_diff_ipi)
summary(adf_diff_ipi_trend)
summary(pp_diff_ipi)
summary(pp_diff_ipi_trend)

# Level test for Indonesia's Consumer Confidence Index (CCI)
adf_level_cci <- ur.df(
  y = id_macroeconomic$lnCCI,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_cci_trend <- ur.df(
  y = id_macroeconomic$lnCCI,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_cci <- ur.pp(
  x = id_macroeconomic$lnCCI,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_cci_trend <- ur.pp(
  x = id_macroeconomic$lnCCI,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Consumer Confidence Index (CCI)
adf_diff_cci <- ur.df(
  y = id_macroeconomic_diff$dlnCCI,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_cci_trend <- ur.df(
  y = id_macroeconomic_diff$dlnCCI,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_cci <- ur.pp(
  x = id_macroeconomic_diff$dlnCCI,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_cci_trend <- ur.pp(
  x = id_macroeconomic_diff$dlnCCI,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Consumer Confidence Index (CCI)
summary(adf_level_cci)
summary(adf_level_cci_trend)
summary(pp_level_cci)
summary(pp_level_cci_trend)
summary(adf_diff_cci)
summary(adf_diff_cci_trend)
summary(pp_diff_cci)
summary(pp_diff_cci_trend)

# Level test for Indonesia's Total Export Value
adf_level_expr <- ur.df(
  y = id_macroeconomic$lnEXPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_expr_trend <- ur.df(
  y = id_macroeconomic$lnEXPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_expr <- ur.pp(
  x = id_macroeconomic$lnEXPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_expr_trend <- ur.pp(
  x = id_macroeconomic$lnEXPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Total Export Value
adf_diff_expr <- ur.df(
  y = id_macroeconomic_diff$dlnEXPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_expr_trend <- ur.df(
  y = id_macroeconomic_diff$dlnEXPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_expr <- ur.pp(
  x = id_macroeconomic_diff$dlnEXPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_expr_trend <- ur.pp(
  x = id_macroeconomic_diff$dlnEXPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Total Export Value
summary(adf_level_expr)
summary(adf_level_expr_trend)
summary(pp_level_expr)
summary(pp_level_expr_trend)
summary(adf_diff_expr)
summary(adf_diff_expr_trend)
summary(pp_diff_expr)
summary(pp_diff_expr_trend)

# Level test for Indonesia's Total Import Value
adf_level_impr <- ur.df(
  y = id_macroeconomic$lnIMPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_level_impr_trend <- ur.df(
  y = id_macroeconomic$lnIMPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_level_impr <- ur.pp(
  x = id_macroeconomic$lnIMPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_level_impr_trend <- ur.pp(
  x = id_macroeconomic$lnIMPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

# 1st Difference test for Indonesia's Total Import Value
adf_diff_impr <- ur.df(
  y = id_macroeconomic_diff$dlnIMPR,
  type = "drift",
  lags = 10,
  selectlags = "BIC"
)

adf_diff_impr_trend <- ur.df(
  y = id_macroeconomic_diff$dlnIMPR,
  type = "trend",
  lags = 10,
  selectlags = "BIC"
)

pp_diff_impr <- ur.pp(
  x = id_macroeconomic_diff$dlnIMPR,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

pp_diff_impr_trend <- ur.pp(
  x = id_macroeconomic_diff$dlnIMPR,
  type = "Z-tau",
  model = "trend",
  lags = "short"
)

## Check the results for Indonesia's Total Import Value
summary(adf_level_impr)
summary(adf_level_impr_trend)
summary(pp_level_impr)
summary(pp_level_impr_trend)
summary(adf_diff_impr)
summary(adf_diff_impr_trend)
summary(pp_diff_impr)
summary(pp_diff_impr_trend)
