# Part 6: Tables and Figures
# Uses the results from the previous scripts.

library(stargazer)
library(latex2exp)

dir.create("outputs", showWarnings = FALSE)

# 1. Descriptive Statistics 

restricted_desc <- wb_regression_new %>%
  select(education_lag5, hiv, condom_female, pol_stability, health_spending) %>%
  as.data.frame()

final_desc <- wb_final %>%
  select(education_lag5, hiv, pol_stability, health_spending) %>%
  as.data.frame()

stargazer(
  restricted_desc,
  type = "html",
  out = "outputs/descriptive_statistics.html",
  title = "Descriptive Statistics - Restricted Sample",
  summary.stat = c("n", "mean", "sd", "min", "max"),
  covariate.labels = c(
    "Female Secondary Enrolment (5-Year Lag)", "Female HIV Prevalence",
    "Female Condom Use", "Political Stability", "Government Health Expenditure"
  ),
  digits = 2
)

stargazer(
  final_desc,
  type = "html",
  out = "outputs/descriptive_statistics_final.html",
  title = "Descriptive Statistics - Final Sample",
  summary.stat = c("n", "mean", "sd", "min", "max"),
  covariate.labels = c(
    "Female Secondary Enrolment (5-Year Lag)", "Female HIV Prevalence",
    "Political Stability", "Government Health Expenditure"
  ),
  digits = 2
)

# 2. Unadjusted Relationship Between Education and HIV 

# Scatter plot based on the sample with female condom-use data.
png("outputs/education_hiv_scatter.png", width = 1800, height = 1200, res = 200)

plot(
  wb_regression_new$education_lag5,
  wb_regression_new$hiv,
  xlab = "Female Secondary School Enrolment (%) - 5-Year Lag",
  ylab = "Female HIV Prevalence (%)",
  main = "Female Education and HIV Prevalence",
  pch = 16
)

abline(model_1, col = "blue")
dev.off()

# 3. Restricted-Sample Regression Tables 

# Display the models together to show how the education coefficient changes as additional controls are included.

labels_condom <- c(
  "Female Secondary Enrolment (5-Year Lag)",
  "Female Condom Use", "Political Stability",
  "Government Health Expenditure", "Linear Time Trend"
)

stargazer(
  model_1, model_2, model_3, model_4, model_5,
  type = "html",
  out = "outputs/combined_regression.html",
  title = "Female Education and HIV Prevalence",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = paste("Model", 1:5),
  covariate.labels = labels_condom,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq")
)

# Same models using the country-clustered standard errors from Part 5.
stargazer(
  model_1, model_2, model_3, model_4, model_5,
  type = "html",
  out = "outputs/combined_regression_clustered.html",
  title = "Female Education and HIV Prevalence",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = paste("Model", 1:5),
  covariate.labels = labels_condom,
  se = lapply(restricted_results, function(x) x$se),
  p = lapply(restricted_results, function(x) x$p),
  p.auto = FALSE,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq"),
  notes = "Country-clustered standard errors in parentheses."
)

# 4. Sample Size Comparisons 

# Show how the number of observations and countries changes after removing each condom-use requirement.

stargazer(
  as.data.frame(sample_comparison_male),
  type = "html", summary = FALSE, rownames = FALSE,
  out = "outputs/sample_comparison_male.html",
  title = "Sample Comparison: Removing Male Condom Use"
)

stargazer(
  as.data.frame(sample_comparison),
  type = "html", summary = FALSE, rownames = FALSE,
  out = "outputs/sample_comparison.html",
  title = "Sample Comparison: Removing Female Condom Use"
)

stargazer(
  as.data.frame(sample_comparison_developing),
  type = "html", summary = FALSE, rownames = FALSE,
  out = "outputs/developing_sample_comparison.html",
  title = "Sample Comparison After Country Exclusions"
)

# Compare the two specifications using the same set of observations.
stargazer(
  model_without_condom, model_with_condom,
  type = "html",
  out = "outputs/condom_comparison.html",
  title = "Regression Comparison: Female Condom Use",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = c("Without Condom Use", "With Condom Use"),
  order = c("^education_lag5$", "^condom_female$", "^pol_stability$",
            "^health_spending$", "^year_trend$"),
  covariate.labels = labels_condom,
  se = lapply(comparison_results[1:2], function(x) x$se),
  p = lapply(comparison_results[1:2], function(x) x$p),
  p.auto = FALSE,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq"),
  notes = "Country-clustered standard errors in parentheses."
)

# Compare estimates before expanding the sample, then include the larger sample.
# Specify the row order so the labels match the variables in all three models.

stargazer(
  model_without_condom, model_with_condom, model_expanded,
  type = "html",
  out = "outputs/expanded_sample_comparison.html",
  title = "Female Education and HIV Prevalence",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = c("Without Condom Use", "With Condom Use", "Expanded Sample"),
  order = c("^education_lag5$", "^condom_female$", "^pol_stability$",
            "^health_spending$", "^year_trend$"),
  covariate.labels = labels_condom,
  se = lapply(comparison_results, function(x) x$se),
  p = lapply(comparison_results, function(x) x$p),
  p.auto = FALSE,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq"),
  notes = "Country-clustered standard errors in parentheses."
)

# Repeat the comparison after applying the country exclusions.
stargazer(
  model_dev_1, model_dev_2, model_dev_3,
  type = "html",
  out = "outputs/developing_regressions.html",
  title = "Regression Comparison After Country Exclusions",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = c("Without Condom Use", "With Condom Use", "Expanded Sample"),
  order = c("^education_lag5$", "^condom_female$", "^pol_stability$",
            "^health_spending$", "^Year$"),
  covariate.labels = labels_condom,
  se = lapply(dev_results, function(x) x$se),
  p = lapply(dev_results, function(x) x$p),
  p.auto = FALSE,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq"),
  notes = "Country-clustered standard errors in parentheses."
)

# 5. Final Regression Table 

# Omit individual country coefficients from the table for readability.
# The last model still includes all the country fixed effects.

stargazer(
  m1, m2, m3, m4, m5,
  type = "html",
  out = "outputs/final_regression_table.html",
  title = "Female Education and HIV Prevalence in Emerging and Developing Economies",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = paste("Model", 1:5),
  covariate.labels = c(
    "Female Secondary Enrolment (5-Year Lag)", "Political Stability",
    "Government Health Expenditure", "Linear Time Trend"
  ),
  omit = "^factor",
  add.lines = list(
    c("Country Fixed Effects", "No", "No", "No", "No", "Yes")
  ),
  se = lapply(final_results, function(x) x$se),
  p = lapply(final_results, function(x) x$p),
  p.auto = FALSE,
  digits = 3,
  keep.stat = c("n", "rsq", "adj.rsq"),
  notes = "Country-clustered standard errors in parentheses."
)

# 6. Countries and Years Included ----

# Add a total row to each country-year table.
add_total <- function(data) {
  bind_rows(
    data,
    tibble(
      `Country Name` = "Total",
      Years = "",
      Observations = sum(data$Observations)
    )
  ) %>%
    as.data.frame()
}

stargazer(
  add_total(country_year_42),
  type = "html", summary = FALSE, rownames = FALSE, digits = 0,
  out = "outputs/country_year_42.html",
  title = "Countries and Years Included - Restricted Sample"
)

stargazer(
  add_total(country_year_expanded),
  type = "html", summary = FALSE, rownames = FALSE, digits = 0,
  out = "outputs/country_year_expanded.html",
  title = "Countries and Years Included - Expanded Sample"
)

# A more compact, three-column list of countries for the poster.
countries <- sort(unique(wb_final$`Country Name`))
n <- ceiling(length(countries) / 3)

country_list <- c(countries, rep("", 3 * n - length(countries)))
country_table <- as.data.frame(matrix(country_list, nrow = n, ncol = 3))
names(country_table) <- rep("Country", 3)

stargazer(
  country_table,
  type = "html", summary = FALSE, rownames = FALSE,
  out = "outputs/expanded_country_summary.html",
  title = paste0(
    "Expanded Sample: ", n_distinct(wb_final$`Country Code`),
    " economies, ", format(nrow(wb_final), big.mark = ","),
    " observations, ", paste(range(wb_final$Year), collapse = "-")
  )
)

# 7. Regression Equations 

# Restricted-sample equation with female condom use.
equation_42 <- paste0(
  "$HIV_{it} = \\beta_0 + \\beta_1 Education_{i,t-5}",
  " + \\beta_2 CondomUse_{it} + \\beta_3 Stability_{it}",
  " + \\beta_4 HealthSpending_{it} + \\beta_5 Year_t + \\epsilon_{it}$"
)

# Final equation with country fixed effects.
equation_final <- paste0(
  "$HIV_{it} = \\beta_0 + \\beta_1 Education_{i,t-5}",
  " + \\beta_2 Stability_{it} + \\beta_3 HealthSpending_{it}",
  " + \\beta_4 Year_t + \\alpha_i + \\epsilon_{it}$"
)

save_equation <- function(equation, filename, width) {
  equation_plot <- ggplot() +
    annotate(
      "text", x = 0, y = 0,
      label = as.character(TeX(equation)),
      parse = TRUE, family = "serif", size = 6
    ) +
    theme_void() +
    coord_cartesian(clip = "off")

  ggsave(filename, equation_plot, width = width, height = 1.5,
         dpi = 300, bg = "white")
}

save_equation(equation_42, "outputs/regression_equation_restricted.png", 15)
save_equation(equation_final, "outputs/regression_equation.png", 13)

# 8. Export Results as CSV 

# Save the numerical results as well as the formatted tables so the data
# can be used for other graphs or analysis.
write_csv(sample_comparison_male, "outputs/sample_comparison_male.csv")
write_csv(sample_comparison, "outputs/sample_comparison.csv")
write_csv(sample_comparison_developing, "outputs/developing_sample_comparison.csv")
write_csv(education_results, "outputs/education_results.csv")
write_csv(country_year_42, "outputs/country_year_42.csv")
write_csv(country_year_expanded, "outputs/country_year_expanded.csv")
write_csv(rownames_to_column(restricted_stats, "Variable"),
          "outputs/descriptive_statistics_restricted.csv")
write_csv(rownames_to_column(final_stats, "Variable"),
          "outputs/descriptive_statistics_final.csv")

# 9. Export HTML Tables as PNGs (Optional) 

# Set to TRUE to save images for the poster. This requires webshot2 and
# Chrome or Chromium. The HTML and CSV outputs do not require a browser.
export_png <- FALSE

if (export_png) {
  html_files <- list.files("outputs", pattern = "\\.html$", full.names = TRUE)

  for (file in html_files) {
    webshot2::webshot(
      url = normalizePath(file),
      file = sub("\\.html$", ".png", file),
      selector = "table",
      zoom = 3
    )
  }
}
