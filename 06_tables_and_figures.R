# Part 6: Poster and Handout Figures
# Uses the results from the previous scripts.

library(stargazer)
library(latex2exp)

dir.create("outputs", showWarnings = FALSE)

# 1. Descriptive Statistics (Poster)

restricted_desc <- wb_regression_new %>%
  select(education_lag5, hiv, condom_female, pol_stability, health_spending) %>%
  as.data.frame()

stargazer(
  restricted_desc,
  type = "html",
  out = "outputs/descriptive_statistics.html",
  title = "Table 1. Descriptive Statistics",
  summary.stat = c("n", "mean", "sd", "min", "max"),
  covariate.labels = c(
    "Female Secondary Enrolment (5-Year Lag)", "Female HIV Prevalence",
    "Female Condom Use", "Political Stability", "Government Health Expenditure"
  ),
  digits = 2,
  notes = paste(
    "Source: World Bank.", nrow(wb_regression_new),
    "country-year observations across",
    n_distinct(wb_regression_new$`Country Code`),
    "economies. Education is lagged five years."
  )
)

# 2. Regression Table for the Restricted Sample (Poster)

labels_condom <- c(
  "Female Secondary Enrolment (5-Year Lag)",
  "Female Condom Use", "Political Stability",
  "Government Health Expenditure", "Linear Time Trend"
)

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

# 3. Compare the Restricted and Expanded Samples (Poster)

# Use the country-filtered comparison: 42 observations in both
# restricted models and 1,105 observations in the expanded model.

stargazer(
  model_dev_1, model_dev_2, model_dev_3,
  type = "html",
  out = "outputs/developing_regressions.html",
  title = "Female Education and HIV Prevalence",
  dep.var.labels = "Female HIV Prevalence (%)",
  column.labels = c(
    paste0("No Condom (", nrow(wb_developing_condom), ")"),
    paste0("With Condom (", nrow(wb_developing_condom), ")"),
    "Expanded Sample"
  ),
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

# 4. Sample Size Comparison (Poster)

# The poster reports the sample sizes before the advanced-economy exclusions.

poster_sample_comparison <- sample_comparison %>%
  mutate(Sample = c("With Condom Use", "Without Condom Use")) %>%
  as.data.frame()

stargazer(
  poster_sample_comparison,
  type = "html", summary = FALSE, rownames = FALSE,
  out = "outputs/sample_comparison.html",
  title = "Sample Size Comparison (Before Country Exclusions)"
)

# 5. Regression Equations (Poster)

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

# 6. Restricted Sample: Countries and Years (Handout)

# Add the total number of observations to the country-year table.
add_total <- function(data) {
  bind_rows(
    data,
    tibble(`Country Name` = "Total", Years = "",
           Observations = sum(data$Observations))
  ) %>%
    as.data.frame()
}

stargazer(
  add_total(country_year_42),
  type = "html", summary = FALSE, rownames = FALSE, digits = 0,
  out = "outputs/country_year_42.html",
  title = "Countries and Years Included"
)

# 7. Final Regression Table with Country Fixed Effects (Handout)

# Hide the individual country coefficients, without removing fixed effects
# from the final model.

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

# 8. Expanded Sample: Countries and Years (Handout)

# Arrange the countries into three columns and display the sample summary.
countries <- sort(unique(wb_final$`Country Name`))
n <- ceiling(length(countries) / 3)
country_list <- c(countries, rep("", 3 * n - length(countries)))
country_table <- matrix(country_list, nrow = n, ncol = 3)

escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

rows_html <- apply(country_table, 1, function(row) {
  paste0("<tr>", paste0("<td>", escape_html(row), "</td>", collapse = ""), "</tr>")
})

html <- paste0(
  '<!DOCTYPE html>
<html>
<head>
<meta charset="UTF-8">
<style>
  body { font-family: "Times New Roman", serif; background: white; margin: 16px; }
  #country-table-container { width: 1050px; }
  h2 { text-align: center; font-size: 24px; margin: 0 0 18px; }
  table { width: 100%; border-collapse: collapse; font-size: 17px; }
  .summary { border-top: 2px solid black; border-bottom: 2px solid black; margin-bottom: 18px; }
  .summary td { width: 33.33%; text-align: center; padding: 12px; }
  .value { font-size: 25px; margin-top: 5px; }
  .countries { border-top: 1px solid black; border-bottom: 2px solid black; }
  .countries td { width: 33.33%; padding: 4px 12px; }
</style>
</head>
<body>
<div id="country-table-container">
<h2>Expanded Sample: Countries and Years</h2>
<table class="summary"><tr>
<td><b>Number of Countries</b><div class="value">',
  n_distinct(wb_final$`Country Code`),
  '</div></td><td><b>Number of Observations</b><div class="value">',
  format(nrow(wb_final), big.mark = ","),
  '</div></td><td><b>Year Range</b><div class="value">',
  paste(range(wb_final$Year), collapse = "&ndash;"),
  '</div></td></tr></table>
<table class="countries">',
  paste(rows_html, collapse = "\n"),
  '</table>
</div>
</body>
</html>'
)

writeLines(html, "outputs/expanded_country_summary.html")

# 9. Export the Poster and Handout Tables as PNGs (Optional)

# Set to TRUE to create PNG images of the seven tables.
# Requires webshot2 and Chrome or Chromium.
export_png <- FALSE

if (export_png) {
  table_files <- c(
    "descriptive_statistics",
    "combined_regression_clustered",
    "developing_regressions",
    "sample_comparison",
    "country_year_42",
    "final_regression_table",
    "expanded_country_summary"
  )

  for (table_name in table_files) {
    selector <- if (table_name == "expanded_country_summary") {
      "#country-table-container"
    } else {
      "table"
    }

    webshot2::webshot(
      url = normalizePath(paste0("outputs/", table_name, ".html")),
      file = paste0("outputs/", table_name, ".png"),
      selector = selector,
      zoom = 3
    )
  }
}
