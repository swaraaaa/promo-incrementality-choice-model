# Run the full pipeline from the project root:  Rscript run_all.R
# Required packages: data.table, ggplot2, mlogit, dfidx, MASS, completejourney
dir.create("output", showWarnings = FALSE); dir.create("figures", showWarnings = FALSE)
if (!file.exists("data_raw/transactions.rds")) source("R/00_get_data.R")
for (s in c("R/01_build_data.R", "R/02_models.R", "R/03_insights.R", "R/04_figures.R", "R/05_targeted_offers.R")) {
  cat("\n=====", s, "=====\n"); source(s, echo = FALSE)
}
