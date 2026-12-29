## VECTOR AUTOREGRESSION (VAR) ESTIMATION USING R PROGRAMMING LANGUAGE
# after ensuring all variables have equal stationarity process, hence we can
# estimate the VAR method to assess the dynamics of each variable.
# In this file, I focus on 4 variables as primary analysis, namely IPI, INF, M2, and BCREDIT

## Load All Library
library(vars)
library(modelsummary)
library(zoo)
library(readxl)
library(dplyr)
library(gt)
library(tidyr)

## Import Cleansed Data
vars_df_level <- read_excel(
  path  = "00-Clean Data.xlsx",
  sheet = "Sheet1",
  na    = "NaN"
)

## View the Structure of level data
str(vars_df_level)

## Convert both date and monthly_date columns into appropriate format
vars_df_level <- vars_df_level %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Create a vector of variables to be defined
variable <- c(
  "IPI", "INF", "M2", "BCREDIT",
  "EXRATE", "JKSE", "BIRATE", "ID10GBY"
)

## Create 1st Differenced dataframe
vars_df_diff <- vars_df_level %>%
  mutate(
    across(
      all_of(variable),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dIPI":"dID10GBY"
  )

## View 1st Differenced Dataframe
vars_df_diff

## Perform Vector Autoregression (VAR) Estimation process
# Step 1: Create a Matrix based on prior dataframe
var_diff_matrix <- vars_df_diff %>%
  select("dIPI":"dID10GBY") %>%
  as.matrix() %>%
  ts(
    start = c(2006, 2),
    frequency = 12
  )
var_diff_matrix # View matrix for VAR estimation

# Step 2: Determine the optimum lag for VAR estimation
lag_selection <- VARselect( # Optimum lag selection based on both constant and trend VAR model
  y       = var_diff_matrix,
  lag.max = 5,
  type    = "both",
  season  = NULL,
  exogen  = NULL
)

print(lag_selection) # View Lag Selection Result

# Step 3: Generate VAR System Equation Result
# VAR estimation based on AIC optimum lag of 3 lags
var_est_aic <- VAR(
  y = var_diff_matrix, p = 3,
  type = "both", season = NULL,
  exogen = NULL
)
summary(var_est_aic) # View estimation result for each variable equation

# VAR estimation based on SIC/BIC optimum lag of 1 lag
var_est_sic <- VAR(
  y = var_diff_matrix, p = 1,
  type = "both", season = NULL,
  exogen = NULL
)
summary(var_est_sic) # View estiamtion result for each variable equation

# Step 4: Perform Diagnostic tests for both estimation results
# VAR Stability test based on eigenvalue modulus
roots_aic <- roots(var_est_aic, modulus = TRUE)
roots_sic <- roots(var_est_sic, modulus = TRUE)

summary(roots_aic) # View Stability test result based on VAR(3)
summary(roots_sic) # View Stability test result based on VAR(1)

# Portmanteau & Breusch-Godfrey Serial Correlation Test, 
# where Null Hypothesis (H0) = no serial correlation (p-value > 0.05)
serial_aic_pt <- serial.test(x = var_est_aic, lags.pt = 12, type = "PT.asymptotic")
serial_sic_pt <- serial.test(x = var_est_sic, lags.pt = 12, type = "PT.asymptotic")

print(serial_aic_pt) # View Portmanteau Serial Correlation Test for VAR(3)
print(serial_sic_pt) # View Portmanteau Serial Correlation Test for VAR(1)

# Multivariate ARCH-LM (Heteroskedasticity) test
arch_aic <- arch.test(x = var_est_aic, lags.multi = 6, multivariate.only = TRUE)
arch_sic <- arch.test(x = var_est_sic, lags.multi = 6, multivariate.only = TRUE)

print(arch_aic) # View Multivariate ARCH-LM test result for VAR(3)
print(arch_sic) # View Multivariate ARCH-LM test result for VAR(1)

# Jarque-Bera (Normality) test
norm_aic <- normality.test(x = var_est_aic, multivariate.only = TRUE)
norm_sic <- normality.test(x = var_est_sic, multivariate.only = TRUE)

print(norm_aic) # View Jarque-Bera (Normality) test for VAR(3)
print(norm_aic) # View Jarque-Bera (Normality) test for VAR(1)

# Step 5: Create a Table for each VAR estimation results, focusing on 4 variables
# namely Economic Output(dIPI), Inflation (dINF), Money Supply (dM2), Bank Credit (dBCREDIT)

primary_equation <- c(
  "dIPI", "dINF", "dM2", "dBCREDIT"
) # Create a list of 4 (four) equations to be extracted

eight_variables <- c(
  "dIPI", "dINF", "dM2", "dBCREDIT",
  "dEXRATE", "dJKSE", "dBIRATE", "dID10GBY"
) # Create a list, in which it contains all variables' name

clean_headers <- c(
  "&Delta;IPI<sub>t</sub>",
  "&Delta;INF<sub>t</sub>",
  "&Delta;M2<sub>t</sub>",
  "&Delta;BCREDIT<sub>t</sub>"
) # Create a list containing headers which represent each equation

# Create equation systems for both VAR(3) and VAR(1) only for 4 variables
var_model_aic <- var_est_aic
var_model_sic <- var_est_sic

var_eqs_aic <- var_est_aic$varresult[primary_equation] # Obtain 4 (four) equations only based on VAR(3)
var_eqs_sic <- var_est_sic$varresult[primary_equation] # Obtain 4 (four) equations only based on VAR(1)

# Provide Names for all dependent variables based on clean headers
names(var_eqs_aic) <- clean_headers
names(var_eqs_sic) <- clean_headers

raw_terms_aic <- names(coef(var_eqs_aic[[1]])) # Extract the lagged-variable names for VAR(3)
raw_terms_sic <- names(coef(var_eqs_sic[[1]])) # Extract the lagged-variable names for VAR(1)

print(raw_terms_aic) # Print out lagged-variable names for VAR(3)
print(raw_terms_sic) # Print out lagged-variable names for VAR(1)

var_aic_p_max <- var_model_aic$p # Extract Maximum number of lags for VAR(3)
var_sic_p_max <- var_model_sic$p # Extract Maximum number of lags for VAR(1)

# Create a function to map both lagged variables and coefficients
lag_map_aic <- unlist(
  lapply(
    seq_len(var_aic_p_max),
    function(lag_k) {
      setNames(
        paste0(eight_variables, "<sub>t-", lag_k, "</sub>"),
        paste0(eight_variables, ".l", lag_k)
      )
    }
  )
) # lagged-variable mapping function for VAR(3) primary equations 

lag_map_sic <- unlist(
  lapply(
    seq_len(var_sic_p_max),
    function(lag_k) {
      setNames(
        paste0(eight_variables, "<sub>t-", lag_k, "</sub>"),
        paste0(eight_variables, ".l", lag_k)
      )
    }
  )
) # lagged-variable mapping function for VAR(1) primary equations

coefficient_map_html_aic <- c(
  lag_map_aic,
  "const" = "Constant",
  "trend" = "Linear Trend"
) # Mapping all coefficients, including both constant and linear trend for VAR(3)

coefficient_map_html_sic <- c(
  lag_map_sic,
  "const" = "Constant",
  "trend" = "Linear Trend"
) # Mapping all coefficients, including both constant and linear trend for VAR(1)

# Giving Name into lagged-variable for all VAR(p) estimation results
lag_variable_aic <- coefficient_map_html_aic[names(coefficient_map_html_aic) %in% raw_terms_aic]
lag_variable_sic <- coefficient_map_html_sic[names(coefficient_map_html_sic) %in% raw_terms_sic]

# Devise a Table that contains estimation results for both VAR(3) and VAR(1) estimations

# gt Table for VAR(3) Estimation Results
table_var_aic_gt <- modelsummary(
  models   = var_eqs_aic,
  output   = "gt",
  stars    = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  estimate = c("{estimate}{stars} [{p.value}]"),
  coef_rename = lag_variable_aic,
  escape   = FALSE,
  notes    = list(
    "***, **, and * denote significance at 1% level, 5% level, and 10% level, respectively.",
    "Standard Errors and p-value of coefficients are presented in parentheses and square brackets",
    "Source: Authors' computation"
  )
) %>%
  opt_table_font(
    font = list("Times New Roman", "Arial")
  ) %>%
  tab_header(
    title    = md("**Vector Autoregression (VAR) Estimation Results with optimum lag (*k*) Equals to 3 (Three)**"),
    subtitle = "With 1st Differenced Data, Covering February 2006 until June 2026 Period of Time"
  ) %>%
  fmt_number(decimals = 3) %>%
  tab_options(
    table.background.color   = "#FFFFFF",
    heading.background.color = "#FFFFFF",
    table.font.size          = px(14)
  ) %>%
  cols_label(
    `&Delta;IPI<sub>t</sub>`     = html("&Delta;IPI<sub>t</sub>"),
    `&Delta;INF<sub>t</sub>`     = html("&Delta;INF<sub>t</sub>"),
    `&Delta;M2<sub>t</sub>`      = html("&Delta;M2<sub>t</sub>"),
    `&Delta;BCREDIT<sub>t</sub>` = html("&Delta;BCREDIT<sub>t</sub>")
  ) %>%
  text_transform(
    locations = cells_body(columns = 1),
    fn = function(x) {
      x_clean <- gsub("&lt;sub&gt;", "<sub>", x, fixed = TRUE)
      x_clean <- gsub("&lt;/sub&gt;", "</sub>", x_clean, fixed = TRUE)
      x_clean <- sub("^d([A-Za-z0-9]+)", "&Delta;\\1", x_clean)
      x_clean
    }
  )

# gt Table for VAR(1) Estiimation Results
table_var_sic_gt <- modelsummary(
  models   = var_eqs_sic,
  output   = "gt",
  stars    = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  estimate = c("{estimate}{stars} [{p.value}]"),
  coef_rename = lag_variable_sic,
  escape   = FALSE,
  notes    = list(
    "***, **, and * denote significance at 1% level, 5% level, and 10% level, respectively.",
    "Standard Errors and p-value of coefficients are presented in parentheses and square brackets",
    "Source: Authors' computation"
  )
) %>%
  opt_table_font(
    font = list("Times New Roman", "Arial")
  ) %>%
  tab_header(
    title    = md("**Vector Autoregression (VAR) Estimation Results with optimum lag (*k*) Equals to 3 (Three)**"),
    subtitle = "With 1st Differenced Data, Covering February 2006 until June 2026 Period of Time"
  ) %>%
  fmt_number(decimals = 3) %>%
  tab_options(
    table.background.color   = "#FFFFFF",
    heading.background.color = "#FFFFFF",
    table.font.size          = px(14)
  ) %>%
  cols_label(
    `&Delta;IPI<sub>t</sub>`     = html("&Delta;IPI<sub>t</sub>"),
    `&Delta;INF<sub>t</sub>`     = html("&Delta;INF<sub>t</sub>"),
    `&Delta;M2<sub>t</sub>`      = html("&Delta;M2<sub>t</sub>"),
    `&Delta;BCREDIT<sub>t</sub>` = html("&Delta;BCREDIT<sub>t</sub>")
  ) %>%
  text_transform(
    locations = cells_body(columns = 1),
    fn = function(x) {
      x_clean <- gsub("&lt;sub&gt;", "<sub>", x, fixed = TRUE)
      x_clean <- gsub("&lt;/sub&gt;", "</sub>", x_clean, fixed = TRUE)
      x_clean <- sub("^d([A-Za-z0-9]+)", "&Delta;\\1", x_clean)
      x_clean
    }
  )

# View Table for VAR(3) Estimation Results
table_var_aic_gt

# View Table for VAR(1) Estimation Results
table_var_sic_gt

# Save both VAR(3) and VAR(1) estimation Results table
gtsave(
  data = table_var_aic_gt,
  filename = "08-Output Result/VAR(3) Estimation.html"
)

gtsave(
  data = table_var_sic_gt,
  filename = "08-Output Result/VAR(1) Estimation.html"
)
