## DESCRIPTIVE STATISTICS OF ALL USED VARIABLES FOR VECTOR AUTOREGRESSION (VAR) ESTIMATION
# After transforming raw data into appropriate format, the next step is to examine
# Statistical Features for all variables used within this project, several of which
# include mean, median, and standard deviation.

## Load Library
library(readxl)
library(dplyr)
library(tidyr)
library(gt)
library(zoo)

## Import cleansed dataset
clean_data_var <- read_excel(
  path  = "00-Clean Data.xlsx",
  sheet = "Sheet1",
  na    = "NaN"
)

## Check data structure
str(clean_data_var)

## Convert both date and monthly_date format into appropriate one
clean_data_var <- clean_data_var %>%
  mutate(
    date = as.Date(date),
    monthly_date = as.yearmon(monthly_date)
  )

## Create a list of labels for all variables
variable_label <- c(
  "IPI"     = "Economic Output",
  "INF"     = "Inflation Rate",
  "M2"      = "M2 Money Supply ",
  "BCREDIT" = "Total Banks Credit",
  "EXRATE"  = "USD/IDR Exchange Rate",
  "JKSE"    = "Jakarta Stock Exchange (JKSE) Overall Index",
  "BIRATE"  = "Bank Indonesia Policy Rate",
  "ID10GBY" = "Indonesia 10-Year Government Bonds Yield"
)

## Design a function to generate Descriptive Statistics Table
create_descriptive_table <- function(
  df, vars = NULL,
  var_labels = NULL,
  title, 
  subtitle,
  data_source, 
  notes = NULL,
  decimals = 3
) {
  df_sub <- if (is.null(vars)) {
    df %>%
      select(
        where(is.numeric)
      )
  } else {
    df %>%
      select(
        {{ vars }}
      )
  }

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
          Max    = ~max(.x, na.rm =TRUE)
        )
      )
    ) %>%
      pivot_longer(
        everything(),
        names_to = c("Variables", ".value"),
        names_sep = "_"
      )
  
  if (!is.null(var_labels)) {
    stats_table <- stats_table %>%
      mutate(
        Variables = recode(Variables, !!!var_labels)
      )
  }

  note_lines <- c(
    paste0("**Data Source** ", data_source),
    "**Note:**<br>1. P25 and P75 present 25th and 75th Percentile of data,
    respectively."
  )
  if (!is.null(notes) && length(notes) > 0) {
    extra_notes <- paste0(
      seq_along(notes) + 1, ". ", notes
    )
    note_lines <- c(note_lines, extra_notes)
  }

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
        paste(
          note_lines,
          collapse = "<br>"
        )
      )
    )
}

## Generate Descriptive Statistics Table that examines all variables
descriptive_stats <- create_descriptive_table(
  df = clean_data_var,
  var_labels = variable_label,
  title = "Descriptive Statistics for All Indonesian Economic Variables",
  subtitle = "Covering January 2006 until June 2026",
  data = "Bank Indonesia, IMF, Investing.com, OECD, theglobaleconomy.com",
  notes = c(
    "Broad Money, Total Banks Credit, USD/IDR Exchange Rate, and JKSE Overall Index
    are transformed into Natural Logarithm form based on Authors' Computation."
  )
)

## Viw Descriptive Statistics table
descriptive_stats

## Save table into .html format 
gtsave(
  data = descriptive_stats,
  filename = "08-Output Result/Descriptive Statistics Table.html"
)
