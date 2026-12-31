# Education’s Impact on Women’s HIV Rates

## Research Question
Is female secondary school enrolment associated with lower HIV prevalence among women aged 15-24 in emerging and developing economies?

This research examines the relationship using World Bank data and econometric analysis in R.

**Authors:** Gemma Iezzi, Annie McDougall, Kavya Nalan and Imaan Saleh

**Statistical analysis and R implementation:** Imaan Saleh

University of Toronto | Munk School of Global Affairs & Public Policy

## Data and Variables
The dataset was obtained from The World Bank Development Indicators - https://databank.worldbank.org/source/world-development-indicators# 

The original dataset used in this analysis is available here: [wbdata.csv](wbdata.csv).

| Variable | Measurement |
|---|---|
| Female secondary school enrolment | Net enrolment (%) |
| Female HIV prevalence | % of females aged 15–24 |
| Female condom use | % of females aged 15–24 |
| Male condom use | % of males aged 15–24 |
| Political stability | Governance score (0–100) |
| Government health expenditure | % of GDP |

## Methodology

The primary explanatory variable is female secondary school net enrolment, while the outcome variable is HIV prevalence among women aged 15–24.

Female secondary school enrolment was lagged by five years to account for the potential delay in the relationship between education and HIV prevalence. For example, enrolment in 2010 was matched with HIV prevalence and control variables measured in 2015.

A series of ordinary least squares (OLS) regressions were estimated, progressively introducing control variables to examine how accounting for other factors changes the relationship between female education and HIV prevalence.

The initial regression model included female condom use, male condom use, political stability, and government health expenditure as control variables. However, limited availability of condom-use data substantially restricted the sample. To increase the sample size, the regressions were re-estimated by first removing male condom use and then female condom use, allowing more countries and years to be included.

The final analysis retains political stability and government health expenditure as control variables. Since education levels may generally increase while HIV prevalence decreases over time, a linear time trend was introduced to account for these broader trends.

Country fixed effects were also included to account for differences between countries, such as geography and historical conditions. This allows the analysis to focus on how changes in education within the same country are associated with changes in HIV prevalence over time, rather than simply comparing countries with different characteristics. :codex-annotation

Additionally, country-clustered standard errors were used, meaning that observations from the same country across different years were not assumed to be independent of one another.

## Sample Selection and Expansion

Limited availability of condom-use data initially restricted the analysis to 27 country-year observations across 22 economies. Removing male condom use increased the sample to 42 observations across 29 economies.

Removing the female condom-use requirement further expanded the sample to 1,482 observations across 134 economies.

Using the IMF classification of advanced economies, the analysis was then restricted to emerging and developing economies, resulting in a final sample of 1,105 observations across 110 economies from 2000 to 2023.

<img width="450" alt="developing_sample_comparison" src="https://github.com/user-attachments/assets/e1a9a1c3-e555-48cc-9300-a8f59e0ca3fa" />

## Descriptive Statistics

The restricted sample contains 42 country-year observations across 29 economies. Average lagged female secondary school enrolment was 45.54%, while average HIV prevalence among women aged 15–24 was 2.33%.
<img width="2013" height="567" alt="descriptive_statistics" src="https://github.com/user-attachments/assets/f948e6d2-1b61-49b1-aa51-fbcbe31a096a" />

## Regression Results

### Restricted 42-Observations Sample

Across all five regression models, female secondary school enrolment was negatively and statistically significantly associated with HIV prevalence.

In Model 5, after accounting for female condom use, political stability, government health expenditure, and a linear time trend, a one-percentage-point increase in lagged female secondary school enrolment was associated with a 0.096-percentage-point decrease in HIV prevalence.

<img width="1808" height="1671" alt="combined_regression_clustered" src="https://github.com/user-attachments/assets/b01d9084-837e-43fb-b456-a3ed4547dc97" />

### Restricted versus Expanded Sample

To distinguish the effect of removing female condom use from the effect of expanding the sample, three regression specifications were compared.

The education coefficient was −0.076 in the restricted sample without condom use, −0.096 with condom use, and −0.049 in the expanded sample of 1,105 observations.

Although the negative association became weaker in the expanded sample, it remained statistically significant at the 1% level.

<img width="1923" height="1710" alt="developing_regressions" src="https://github.com/user-attachments/assets/9c37a05f-cc2e-4036-b20f-1eb2faf1729b" />

### Expanded Sample and Country Fixed Effects

To account for time-invariant differences between countries, country fixed effects were introduced in the final regression model.

After including country fixed effects, the education coefficient weakened substantially from −0.049 to −0.008 and was no longer statistically significant.

This suggests that the negative relationship observed in earlier models may be partly explained by differences between countries rather than changes in education within individual countries over time. However, this does not invalidate the earlier findings, which demonstrate a statistically significant association between female education and HIV prevalence across countries. Rather, it highlights the complexity of this relationship and the importance of considering broader socioeconomic and institutional factors when interpreting the results.

<img width="1812" height="1619" alt="final_regression_table" src="https://github.com/user-attachments/assets/30fa0178-7de2-45dd-a77b-12a60ef7dc1f" />

## Research Limitations

- **Confounding:** Socioeconomic conditions, gender inequality and access to healthcare may influence both education and HIV prevalence.
- **Reverse causality:** HIV-related health challenges may affect school attendance rather than education influencing HIV prevalence alone.
- **Missing data:** Limited availability of condom-use data restricts sample coverage. Removing these controls expands the sample but introduces potential omitted variable bias.
- **Measurement:** Country-level data cannot establish whether the individuals attending school are the same individuals affected by HIV.
- **Causality:** The regression results identify associations rather than establishing a causal relationship.

## Conclusion and Policy Implications

The findings indicate a negative association between female secondary school enrolment and HIV prevalence among young women in emerging and developing economies. However, the relationship weakens after accounting for country fixed effects, highlighting the importance of broader socioeconomic and institutional conditions.

Policies that improve girls' access to secondary education may complement existing HIV prevention strategies, particularly when combined with improved healthcare access, sexual health education and initiatives addressing gender inequality.

Further research using individual-level data and more comprehensive control variables would help establish a clearer understanding of the relationship.

## Reproducing the Analysis

The complete statistical analysis, including all regression models, tables and figures, can be reproduced using the provided R scripts and World Bank dataset.

### Instructions

1. Click **Code → Download ZIP** on this repository.
2. Unzip the downloaded folder.
3. Open RStudio and select the folder as your working directory.
4. Install the required R packages:

```r
install.packages(c("tidyverse", "psych", "sandwich", "lmtest",
                   "stargazer", "latex2exp"))
```

5. Run the master script:

```r
source("07_run.R")
```

All six analysis scripts will execute sequentially, and the generated tables and figures will be saved in the `outputs` folder.

### Optional: Export Tables as PNG Images

Install the `webshot2` package:

```r
install.packages("webshot2")
```

Ensure Chrome or Chromium is installed, change `export_png <- FALSE` to `export_png <- TRUE` in `06_tables_and_figures.R`, and run the master script again.

### Exploring and Modifying the Analysis

Readers can examine the original dataset, modify control variables, adjust the education lag, change sample restrictions and estimate alternative regression specifications.

The numbered R scripts can also be run individually in sequence to explore each stage of the research.

After running the analysis, the final dataset can be accessed using:

```r
View(wb_final)
```

Readers can estimate their own regression models using the available variables.
