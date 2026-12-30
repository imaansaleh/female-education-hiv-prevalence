# Female Education and HIV Prevalence
# Run the complete analysis from the project folder.

# Install the required packages once, if needed:
# install.packages(c("tidyverse", "psych", "sandwich", "lmtest",
#                    "stargazer", "latex2exp"))

packages <- c("tidyverse", "psych", "sandwich", "lmtest",
              "stargazer", "latex2exp")

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop("Install the following R packages first: ",
       paste(missing_packages, collapse = ", "))
}

# Run each stage in order.
source("01_data_preparation.R", print.eval = TRUE)
source("02_exploratory_analysis.R", print.eval = TRUE)
source("03_preliminary_regressions.R", print.eval = TRUE)
source("04_sample_expansion.R", print.eval = TRUE)
source("05_final_regressions.R", print.eval = TRUE)
source("06_tables_and_figures.R", print.eval = TRUE)

message("Analysis complete. Tables and figures are in the outputs folder.")
