# Part 4: Sample Expansion
# Uses the lagged dataset and initial regression sample from Part 3.

# 1. Reconsider Male Condom Use 

# Model 3 removed male condom use but used the original sample.
# Does no longer requiring male condom-use data increase the sample?

wb_regression_new <- wb_lagged %>%
  drop_na(
    education_lag5, hiv, condom_female,
    pol_stability, health_spending
  ) %>%
  mutate(year_trend = Year - min(Year))

sample_comparison_male <- tibble(
  Sample = c("Both condom-use controls", "Female condom use only"),
  Observations = c(nrow(wb_regression), nrow(wb_regression_new)),
  Countries = c(
    n_distinct(wb_regression$`Country Code`),
    n_distinct(wb_regression_new$`Country Code`)
  )
)

print(sample_comparison_male)

model5 <- lm(
  hiv ~ education_lag5 + condom_female + pol_stability + health_spending,
  data = wb_regression_new
)

summary(model5)

lmtest::coeftest(model5, vcov. = sandwich::vcovHC(model5, type = "HC3"))

# Some countries have more than one observation, so account for potential correlation within countries using clustered standard errors.

lmtest::coeftest(
  model5,
  vcov. = sandwich::vcovCL(
    model5, cluster = wb_regression_new$`Country Code`, type = "HC1"
  ),
  df = n_distinct(wb_regression_new$`Country Code`) - 1
)

# 2. Examine the Revised Sample 

restricted_vars <- c(
  "education_lag5", "hiv", "condom_female",
  "pol_stability", "health_spending"
)

restricted_stats <- psych::describe(
  wb_regression_new %>% select(all_of(restricted_vars))
) %>%
  select(n, mean, sd, min, max)

print(restricted_stats)

# Which country has the highest lagged enrolment?
wb_regression_new %>%
  filter(education_lag5 == max(education_lag5)) %>%
  select(`Country Name`, Year, education_lag5)

# Check sensitivity to excluding St. Kitts and Nevis
wb_regression_updated <- wb_regression_new %>%
  filter(`Country Name` != "St. Kitts and Nevis")

updated_stats <- psych::describe(
  wb_regression_updated %>% select(all_of(restricted_vars))
) %>%
  select(n, mean, sd, min, max)

print(updated_stats)

model_updated <- update(model5, data = wb_regression_updated)
summary(model_updated)

# 3. Regression Models with Female Condom Use 

# Add controls one at a time using the same revised sample.
# Keep St. Kitts and Nevis in this comparison.

model_1 <- lm(hiv ~ education_lag5, data = wb_regression_new)

model_2 <- lm(
  hiv ~ education_lag5 + condom_female,
  data = wb_regression_new)

model_3 <- lm(
  hiv ~ education_lag5 + condom_female + pol_stability,
  data = wb_regression_new)

model_4 <- model5

# Include a linear time trend to account for changes in HIV prevalence over time.
model_5 <- update(model_4, . ~ . + year_trend)

models <- list(model_1, model_2, model_3, model_4, model_5)
lapply(models, summary)

# 4. Reconsider Female Condom Use 

# First remove female condom use from the regression WITHOUT changing the sample. 
#This separates a change in controls from a change in observations.

model_with_condom <- model_5
model_without_condom <- update(model_with_condom, . ~ . - condom_female)

# Now allow additional observations where condom-use data are missing.
wb_no_condom <- wb_lagged %>%
  drop_na(education_lag5, hiv, pol_stability, health_spending) %>%
  mutate(year_trend = Year - min(Year))

sample_comparison <- tibble(
  Sample = c("With female condom use", "Without condom use"),
  Observations = c(nrow(wb_regression_new), nrow(wb_no_condom)),
  Countries = c(
    n_distinct(wb_regression_new$`Country Code`),
    n_distinct(wb_no_condom$`Country Code`)
  )
)

print(sample_comparison)

model_expanded <- update(model_without_condom, data = wb_no_condom)

# Compare the two restricted-sample specifications with the expanded sample.
comparison_models <- list(
  model_without_condom, model_with_condom, model_expanded
)

comparison_data <- list(wb_regression_new, wb_regression_new, wb_no_condom)
lapply(comparison_models, summary)

# 5. Country Selection 

# Review the countries included in the expanded sample.
sort(unique(wb_no_condom$`Country Name`))

# Restrict the analysis to emerging and developing economies using the IMF classification of advanced economies.
# Advanced economies present in the sample are manually excluded

advanced_countries <- c(
  "Australia", "Bulgaria", "Canada", "Croatia",
  "Denmark", "Estonia", "Greece", "Iceland",
  "Ireland", "Italy", "Latvia", "Lithuania",
  "Luxembourg", "Malta", "Netherlands",
  "New Zealand", "Norway", "Portugal",
  "Singapore", "Slovak Republic", "Slovenia",
  "Spain", "Switzerland"
)

excluded_countries <- c(advanced_countries, "Cuba")

wb_developing <- wb_no_condom %>%
  filter(!`Country Name` %in% excluded_countries)

wb_developing_condom <- wb_regression_new %>%
  filter(!`Country Name` %in% excluded_countries)

sample_comparison_developing <- tibble(
  Sample = c("With condom use", "Without condom use"),
  Observations = c(nrow(wb_developing_condom), nrow(wb_developing)),
  Countries = c(
    n_distinct(wb_developing_condom$`Country Code`),
    n_distinct(wb_developing$`Country Code`)
  )
)

print(sample_comparison_developing)

# 6. Repeat the Regression Comparison After Country Exclusions 

# Original sample, without female condom use
model_dev_1 <- lm(
  hiv ~ education_lag5 + pol_stability + health_spending + Year,
  data = wb_developing_condom
)

# Same sample, with female condom use
model_dev_2 <- update(model_dev_1, . ~ . + condom_female)

# Expanded sample, without female condom use
model_dev_3 <- update(model_dev_1, data = wb_developing)

dev_models <- list(model_dev_1, model_dev_2, model_dev_3)
dev_data <- list(wb_developing_condom, wb_developing_condom, wb_developing)
lapply(dev_models, summary)

# Dropping condom use allows for a much larger sample, but we lose
#an important control. Next, estimate the final models on the expanded
# sample and account for differences across countries.
