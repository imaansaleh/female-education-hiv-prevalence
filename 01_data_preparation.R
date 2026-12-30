# Female Education and HIV Prevalence
# Part 1: Data Preparation

library(tidyverse)

# 1. Import World Bank Data 

worldbank <- read_csv(
  "wbdata.csv",
  na = c("..", ""),
  col_types = cols(.default = col_character())
)

# Check which indicators are available in the original download
worldbank %>%
  filter(!is.na(`Series Code`)) %>%
  distinct(`Series Name`, `Series Code`)

# 2. Select Variables 

# Female secondary enrolment is the main explanatory variable,
# HIV prevalence among women aged 15-24 is the outcome.
# I initially included four controls to account for other factors that may be associated with HIV prevalence.

indicator_names <- c(
  "SE.SEC.NENR.FE" = "education",
  "SH.HIV.1524.FE.ZS" = "hiv",
  "SH.CON.1524.FE.ZS" = "condom_female",
  "SH.CON.1524.MA.ZS" = "condom_male",
  "GOV_WGI_PV_SC" = "pol_stability",
  "SH.XPD.GHED.GD.ZS" = "health_spending"
)

wb_selected <- worldbank %>%
  filter(`Series Code` %in% names(indicator_names)) %>%
  mutate(Variable = unname(indicator_names[`Series Code`]))

# 3. Reshape the Data 

# The original CSV has a separate column for each year.
# Reshape it so that each row represents one country, year and indicator.

wb_reduced <- wb_selected %>%
  pivot_longer(
    cols = matches("^\\d{4} \\[YR\\d{4}\\]$"),
    names_to = "Year",
    values_to = "Value"
  ) %>%
  mutate(
    Year = as.integer(substr(Year, 1, 4)),
    Value = as.numeric(Value)
  ) %>%
  select(`Country Name`, `Country Code`, Year, Variable, Value)

# Check for duplicate country-year-indicator observations
stopifnot(!anyDuplicated(wb_reduced[c("Country Code", "Year", "Variable")]))

# Give each indicator its own column for the regression analysis
worldbank_wide <- wb_reduced %>%
  pivot_wider(
    names_from = Variable,
    values_from = Value
  ) %>%
  arrange(`Country Code`, Year)

# 4. Check the Reshaped Dataset ----

names(worldbank_wide)
head(worldbank_wide)
nrow(worldbank_wide)
n_distinct(worldbank_wide$`Country Code`)
range(worldbank_wide$Year)

# Keep missing values for now. The next step is to check how much data overlaps between the selected indicators before defining the sample.

