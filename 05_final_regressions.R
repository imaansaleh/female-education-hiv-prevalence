# Part 5: Final Regressions
# Uses the expanded sample and comparison models from Part 4.

# 1. Confirm the Final Sample

# Use the same set of country-year observations for all five final models.

wb_final <- wb_developing %>%
  drop_na(hiv, education_lag5, pol_stability, health_spending,
          Year, `Country Code`)

nrow(wb_final)
n_distinct(wb_final$`Country Code`)
range(wb_final$Year)

# 2. Final Regression Models

#Model 1: Education only
m1 <- lm(hiv ~ education_lag5, data = wb_final)

#Model 2: Add political stability
m2 <- lm(hiv ~ education_lag5 + pol_stability, data = wb_final)

#Model 3: Add government health expenditure
m3 <- lm(
  hiv ~ education_lag5 + pol_stability + health_spending,
  data = wb_final
)

# Model 4: Add a linear time trend
m4 <- lm(
  hiv ~ education_lag5 + pol_stability + health_spending + Year,
  data = wb_final
)

#Model 5: Add country fixed effects to account for differences between countries that do not change over time.
m5 <- lm(
  hiv ~ education_lag5 + pol_stability + health_spending + Year +
    factor(`Country Code`),
  data = wb_final
)

models_final <- list(m1, m2, m3, m4, m5)

# Verify that each model uses the same sample
sapply(models_final, nobs)
stopifnot(all(sapply(models_final, nobs) == nrow(wb_final)))

lapply(models_final, summary)

# 3. Country-Clustered Standard Errors 

# Repeated observations from the same country may be correlated.
# Cluster standard errors by country and use the number of clusters minus one as the degrees of freedom for calculating p-values.

# One function for all model comparisons to keep inference consistent.
cluster_results <- function(model, data) {
  stopifnot(nobs(model) == nrow(data))
  stopifnot(!anyNA(data$`Country Code`))

  G <- n_distinct(data$`Country Code`)
  stopifnot(G > 1)

  clustered_vcov <- sandwich::vcovCL(
    model,
    cluster = data$`Country Code`,
    type = "HC1"
  )

  se <- sqrt(diag(clustered_vcov))
  p <- 2 * pt(-abs(coef(model)[names(se)] / se), df = G - 1)

  list(
    se = se,
    p = p,
    test = lmtest::coeftest(model, vcov. = clustered_vcov, df = G - 1)
  )
}

# Apply the same approach to the earlier sample comparisons
restricted_results <- lapply(models, cluster_results, data = wb_regression_new)
comparison_results <- Map(cluster_results, comparison_models, comparison_data)
dev_results <- Map(cluster_results, dev_models, dev_data)

# Clustered inference for the five final models
final_results <- lapply(models_final, cluster_results, data = wb_final)

# Compare the education coefficient across final models
education_results <- Map(
  function(result, model) {
    tibble(
      Estimate = coef(model)[["education_lag5"]],
      SE = result$se[["education_lag5"]],
      P_value = result$p[["education_lag5"]],
      Observations = nobs(model)
    )
  },
  final_results,
  models_final
) %>%
  bind_rows() %>%
  mutate(Model = 1:5, .before = 1)

print(education_results)

# 4. Final Descriptive Statistics and Country-Year Coverage 

final_stats <- psych::describe(
  wb_final %>% select(education_lag5, hiv, pol_stability, health_spending)
) %>%
  select(n, mean, sd, min, max)

print(final_stats)

# Summarise which years each country contributes to both samples.
country_years <- function(data) {
  data %>%
    group_by(`Country Name`) %>%
    summarise(
      Years = paste(sort(unique(Year)), collapse = ", "),
      Observations = n(),
      .groups = "drop"
    ) %>%
    arrange(`Country Name`)
}

country_year_42 <- country_years(wb_regression_new)
country_year_expanded <- country_years(wb_final)

print(country_year_42, n = Inf)
print(country_year_expanded, n = Inf)

# The final estimates represent associations rather than causal effects.
# Country fixed effects account for time-invariant differences, but time-varying confounding may remain, especially after removing condom use.
