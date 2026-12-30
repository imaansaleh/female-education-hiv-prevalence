# Part 3: Preliminary Regressions
# Uses the reshaped dataset from Part 1.

# 1. Five-Year Education Lag 

# Education may have delayed effects on HIV prevalence.
# Match female secondary school enrolment from five years earlier with HIV prevalence and control variables measured in the same outcome year.
# For example: 2010 enrolment is matched with 2015 HIV prevalence and controls.

education_lag <- worldbank_wide %>%
  transmute(
    `Country Code`,
    Year = Year + 5,
    education_lag5 = education
  )

wb_lagged <- worldbank_wide %>%
  left_join(education_lag, by = c("Country Code", "Year"))

# 2. Construct the Initial Regression Sample 

# Keep observations where lagged education, HIV and all four controls are available. This is our starting point for comparing models.

regression_vars <- c(
  "education_lag5", "hiv", "condom_female", "condom_male",
  "pol_stability", "health_spending"
)

wb_regression <- wb_lagged %>%
  drop_na(all_of(regression_vars))

nrow(wb_regression)
n_distinct(wb_regression$`Country Code`)

# Check how country-year coverage changes after lagging education
lagged_years <- wb_regression %>%
  group_by(`Country Name`) %>%
  summarise(
    Years = paste(sort(unique(Year)), collapse = ", "),
    Observations = n(),
    .groups = "drop"
  ) %>%
arrange(`Country Name`)

print(lagged_years, n = Inf)

lagged_stats <- psych::describe(
  wb_regression %>% select(all_of(regression_vars))
) %>%
  select(n, mean, sd, min, max)

print(lagged_stats)

# 3. Initial OLS Regressions

# Model 1: Education only
model1 <- lm(hiv ~ education_lag5, data = wb_regression)

summary(model1)
  
# Model 2: Add all four controls
model2 <- lm(
  hiv ~ education_lag5 + condom_female + condom_male +
    pol_stability + health_spending,
  data = wb_regression
)

summary(model2)

# Model 3: Remove male condom use but keep the observations unchanged
# to see how the results change when this control is removed.
model3 <- lm(
  hiv ~ education_lag5 + condom_female + pol_stability + health_spending,
  data = wb_regression
)

summary(model3)

# 4. Sensitivity to Country Selection

#Revisit the concern about Guyana and St. Kitts and Nevis from the descriptive analysis.

wb_regression_check <- wb_regression %>%
  filter(!`Country Name` %in% c("Guyana", "St. Kitts and Nevis"))

model4 <- lm(
  hiv ~ education_lag5 + condom_female + pol_stability + health_spending,
  data = wb_regression_check
)

summary(model4)

# 5. Robust Standard Errors 

#Check inference using heteroskedasticity-robust standard errors.

lmtest::coeftest(model3, vcov. = sandwich::vcovHC(model3, type = "HC3"))
lmtest::coeftest(model4, vcov. = sandwich::vcovHC(model4, type = "HC3"))

#The sample is still small because all four controls were required.
#Would dropping the male condom-use requirement increase the sample?
