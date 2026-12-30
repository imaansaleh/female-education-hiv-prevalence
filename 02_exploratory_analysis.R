# Part 2: Exploratory Analysis

# 1. Data Availability 

analysis_vars <- unname(indicator_names)

# How many country-year observations are available for each indicator?
availability <- worldbank_wide %>%
  summarise(across(all_of(analysis_vars), ~ sum(!is.na(.x)))) %>%
  pivot_longer(
    everything(),
    names_to = "Variable",
    values_to = "Observations"
  )

print(availability)

# 2. Overlap Between Indicators 

# Which countries have data for all six variables in the same year?
wb_descriptive <- worldbank_wide %>%
  drop_na(all_of(analysis_vars))

nrow(wb_descriptive)
n_distinct(wb_descriptive$`Country Code`)
sort(unique(wb_descriptive$`Country Name`))

# Check which years are available for each country
wb_years <- wb_descriptive %>%
  group_by(`Country Name`) %>%
  summarise(
    Years = paste(sort(unique(Year)), collapse = ", "),
    Observations = n(),
    .groups = "drop"
  ) %>%
  arrange(`Country Name`)

print(wb_years, n = Inf)
sort(unique(wb_descriptive$Year))

# 3. Descriptive Statistics 
# Initial summary statistics based on observations with all six indicators.
# Education has not been lagged yet.

initial_stats <- psych::describe(
  wb_descriptive %>% select(all_of(analysis_vars))
) %>%
  select(n, mean, sd, min, max)

print(initial_stats)

# 4. Sensitivity to Country Selection 

# Would excluding Guyana and St. Kitts and Nevis make a difference to the initial descriptive statistics?

wb_descriptive_check <- wb_descriptive %>%
  filter(!`Country Name` %in% c("Guyana", "St. Kitts and Nevis"))

sensitivity_stats <- psych::describe(
  wb_descriptive_check %>% select(all_of(analysis_vars))
) %>%
  select(n, mean, sd, min, max)

print(sensitivity_stats)

# Keep both countries in the initial sample for now.
# Next, lag education by five years and reassess country-year coverage.
