# =============================================================================
# 00_get_data.R  -  download the 84.51 / Kroger Complete Journey (2017) data
# The raw files (~40 MB) are not stored in the repo.
# =============================================================================
if (!requireNamespace("completejourney", quietly = TRUE)) install.packages("completejourney")
library(completejourney)
dir.create("data_raw", showWarnings = FALSE)

products <- completejourney::products
save(products, file = "data_raw/products.rda")
saveRDS(get_transactions(), "data_raw/transactions.rds")   # full year, ~1.47M rows
saveRDS(get_promotions(),   "data_raw/promotions.rds")     # display + mailer flags
cat("Data saved to data_raw/\n")
