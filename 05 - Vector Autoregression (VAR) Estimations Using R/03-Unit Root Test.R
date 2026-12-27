## UNIT ROOT TEST WITH ADF AND PP APPROACHES USING R PROGRAMMING LANGUAGE
# To test the stationarity properties of all time series variables, we need to implement unit roo test,
# utilizing two well-known estimations, namely Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP)
# unit root test. Therefore, this file main objective is to demonstrate how to test for stationarity
# with R Programming language.

## Load all library
library(readxl)
library(dplyr)
library(urca)
library(tidyr)
library(purrr)
library(gt)
library(zoo)

## Perform data importing process
tsdata <- read_excel(
  path  = "00-Clean Data.xlsx",
  sheet = "Sheet1",
  na    = "NaN"
)

## Inspect data structure
str(tsdata)

## Convert both date and monthly_date columns into appropriate format
tsdata <- tsdata %>%
  mutate(
    date         = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Create a vector of variables to be defined
vars <- c(
  "IPI", "INF", "M2", "BCREDIT",
  "EXRATE", "JKSE", "BIRATE", "ID10GBY"
)

## Create 1st Differenced dataframe, anticipating for any non-stationary variable
tsdata_diff <- tsdata %>%
  mutate(
    across(
      all_of(vars),
      ~.x - lag(.x, n = 1),
      .names = "d{.col}"
    )
  ) %>%
  drop_na() %>%
  select(
    date, monthly_date, "dIPI": "dID10GBY"
  )

## View 1st Differenced Dataframe
tsdata_diff

## Create A Function to generate ADF and PP Unit Root Test Results
# 1. Generate ADF Test Results compared to the critical values
extract_adf_result <- function(
  x, model = c("none", "drift", "trend"),
  max_lag = NULL,
  selectlags = c("Fixed", "AIC", "BIC")
) {
  model <- match.arg(model)

  fit <- ur.df(
    x, type = model, 
    lags = max_lag, 
    selectlags = selectlags
  )
  stat <- fit@teststat[1,1]
  cval <- fit@cval[1, ]

  stars <- case_when(
    stat < cval["1pct"]  ~ "***",
    stat < cval["5pct"]  ~ "**",
    stat < cval["10pct"] ~ "*",
    TRUE                 ~ ""
  )

  opt_lag <- sum(
    grepl(
      "^z\\.diff\\.lag",
      rownames(fit@testreg$coefficients)
    )
  )
  sprintf(
    "%.3f%s [%d]", stat, stars,
    opt_lag
  )
}

# 2. Generate PP Test Results compared to the critical values
extract_pp_result <- function(
  x, model = c("constant", "trend"),
  lags = c("short", "long"),
  use_lag = NULL
) {
  model <- match.arg(model)

  fit <- if (is.null(use_lag)) {
    ur.pp(
      x, type = "Z-tau", 
      model = model,
      lags = lags
    )
  } else {
    ur.pp(
      x, type = "Z-tau", 
      model = model,
      use.lag = use_lag
    )
  }

  stat <- fit@teststat[1]
  cval <- fit@cval[1, ]

  stars <- case_when(
    stat < cval["1pct"]  ~ "***",
    stat < cval["5pct"]  ~ "**",
    stat < cval["10pct"] ~ "*",
    TRUE                 ~ ""
  )

  # Extract bandwidth of PP Test (Bartlett truncation lag);
  # fallback to Newey-West formula if slot differs
  bandwidth_pp <- tryCatch(
    as.integer(fit@aux.Z@lag),
    error = function(e) {
      if (!is.null(use_lag)) {
        as.integer(use_lag)
      } else {
        n_obs <- length(x)
        mult <- if (identical(lags, "long")) 12 else 4
        as.integer(
          floor(
            mult * (n_obs / 100)^(1/4)
          )
        )
      }
    }
  )

  sprintf(
    "%.3f%s [%d]", stat,
    stars, bandwidth_pp
    )
}

## Perform Test for Prior Devised Function to ascertain the functionality
# ADF Unit Root Test
extract_adf_result(
  x          = tsdata$IPI,
  model      = "trend",
  max_lag    = 10,
  selectlags = "BIC"
)

# PP Unit Root Test
extract_pp_result(
  x     = tsdata$IPI,
  model = "trend",
  lags  = "short"
)

## Create a function to generate Unit Root Test Results dataframe
urtest_dframe <- function (
  df_level,
  df_differenced,
  vars,
  adf_model      = c("none", "drift", "trend"),
  pp_model       = c("constant", "trend"),
  adf_max_lags   = NULL,
  adf_select_lag = c("Fixed", "AIC", "BIC"),
  pp_lags        = c("short", "long"),
  pp_use_lag     = NULL
) {
  map_dfr(
    vars, 
    function(v) {
      x_level <- df_level[[v]]
      x_differenced <- df_differenced[[paste0("d", v)]]

      tibble(
        Variable  = v,
        ADF_level = extract_adf_result(x = x_level, model = adf_model, max_lag = adf_max_lags, selectlags = adf_select_lag),
        ADF_diff  = extract_adf_result(x = x_differenced, model = adf_model, max_lag = adf_max_lags, selectlags = adf_select_lag),
        PP_level  = extract_pp_result(x = x_level, model = pp_model, lags = pp_lags, use_lag = pp_use_lag),
        PP_diff   = extract_pp_result(x = x_differenced, model = pp_model, lags = pp_lags, use_lag = pp_use_lag)
      )
    }
  )
}

## Perform simulation based on devised urtest_dframe function
urtest_result <- urtest_dframe(
  df_level       = tsdata,
  df_differenced = tsdata_diff,
  vars           = vars,
  adf_model      = "trend",
  pp_model       = "trend",
  adf_max_lags   = 10,
  adf_select_lag = "AIC",
  pp_lags        = "short",
  pp_use_lag     = NULL
)

## View the urtest_result based on urtest_dframe() function
urtest_result

## Define a function to generate gt table of Unit Root Test Results
genr_table_gt_urtest <- function(
  data_frame,
  title,
  subtitle,
  notes = character(),
  font_family = NULL,
  font_size = "14px"
) {
  gt_table <- data_frame %>%
    gt() %>%
    fmt_markdown(columns = c(ADF_level, ADF_diff, PP_level, PP_diff)) %>%
    tab_spanner(label = "ADF Test", columns = c(ADF_level, ADF_diff)) %>%
    tab_spanner(label = "PP Test", columns = c(PP_level, PP_diff)) %>%
    cols_label(
      Variable   = "Variable",
      ADF_level  = "Level",
      ADF_diff   = "1st Difference",
      PP_level   = "Level",
      PP_diff    = "1st Difference"
    ) %>%
    tab_header(
      title    = md(title),
      subtitle = md(subtitle)
    ) %>%
    opt_table_font(
      font = list(google_font(name = font_family), default_fonts())
    ) %>%
    tab_style(
      style = cell_text(size = px(as.numeric(gsub("px", "", font_size)))),
      locations = cells_body()
    ) %>%
    tab_options(
      table.background.color         = "#FFFFFF",
      heading.background.color       = "#FFFFFF",
      column_labels.background.color = "#FFFFFF"
    )

  legend_note <- paste0(
    "Note: ***, **, and * denote significance at 1%, 5%, and 10%, respectively. ",
    "For ADF test, [k] represents the optimal lag selected by AIC (maximum lag = 10); ",
    "on the otber hand, Phillips-Perron [k] denotes the Bartlett bandwidth."
  )

  gt_table <- gt_table %>% 
    tab_source_note(
      source_note = md(legend_note)
    )

  if (length(notes) > 0) {
    for (nt in notes) {
      gt_table <- gt_table %>% tab_source_note(source_note = md(nt))
    }
  }

  gt_table
}

## Execute the function
urtest_table <- genr_table_gt_urtest(
  data_frame = urtest_result,
  title = "**Unit Root Test Results for Indonesian Variables**",
  subtitle = "Over the Period of January 2006 until June 2026",
  font_family = "Times New Roman",
  notes = c(
    "Data Source: Bank Indonesia, IMF, Investing.com, OECD, theglobaleconomy.com"
  )
)

## View the Results based on prior code
urtest_table

## Save Unit Root test gt table result as .html
gtsave(
  data = urtest_table,
  filename = "08-Output Result/Unit Root test table.html"
)
