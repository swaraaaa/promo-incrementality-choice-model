# =============================================================================
# 01_build_data.R
# Build a household-level brand choice dataset for SHAMPOO from the
# 84.51 / Kroger "Complete Journey" 2017 data (completejourney R package).
#
# Output: output/choice_long.rds  (one row per choice occasion x alternative)
# =============================================================================
suppressMessages(library(data.table))
set.seed(42)

load("data_raw/products.rda")
products     <- as.data.table(products)
transactions <- as.data.table(readRDS("data_raw/transactions.rds"))
promotions   <- as.data.table(readRDS("data_raw/promotions.rds"))

# ---- 1. Shampoo products and package size in oz -----------------------------
sh <- products[product_category == "HAIR CARE PRODUCTS" & product_type == "SHAMPOO"]
sh[, size_oz := as.numeric(sub("^\\s*([0-9.]+).*$", "\\1", package_size))]
sh[!grepl("OZ", package_size) | size_oz < 3 | size_oz > 40, size_oz := NA]

# ---- 2. Define the choice alternatives --------------------------------------
# Manufacturer names are anonymised in the data, so brands are labelled by
# price tier. Tiers come from average shelf price per oz (computed below).
# Private label is under 1% of shampoo trips, too thin to model as a choice;
# it is analysed descriptively in 03_insights.R instead.
top_mfr <- c("2296", "2350", "361", "764", "1628", "5103")
sh[, alt := fifelse(manufacturer_id %in% top_mfr & brand == "National",
                    paste0("M", manufacturer_id), NA_character_)]
sh <- sh[!is.na(alt)]
# ~29% of shampoo SKUs have no package size: impute the brand's median size
sh[, size_imputed := is.na(size_oz)]
sh[, size_oz := fifelse(is.na(size_oz), median(size_oz, na.rm = TRUE), size_oz), by = alt]

tx <- merge(transactions, sh[, .(product_id, alt, size_oz)], by = "product_id")
tx <- tx[quantity > 0 & sales_value > 0]
tx[, shelf_oz := (sales_value + retail_disc + coupon_match_disc) / (quantity * size_oz)]
tx[, paid_oz  := sales_value / (quantity * size_oz)]          # loyalty-card price
tx[, on_disc  := retail_disc > 0]
tx[, month := as.integer(format(transaction_timestamp, "%m"))]

# share of all shampoo occasions covered by these alternatives (for the README)
all_sh <- merge(transactions, products[product_type == "SHAMPOO", .(product_id)], by = "product_id")
coverage <- uniqueN(tx$basket_id) / uniqueN(all_sh$basket_id)

# ---- 3. Price each alternative faced in each store-week ---------------------
# Hierarchy: store-week -> chain-week -> store-month -> alt overall median.
p_sw <- tx[, .(p_sw = median(paid_oz)), by = .(alt, store_id, week)]
p_w  <- tx[, .(p_w  = median(paid_oz)), by = .(alt, week)]
p_sm <- tx[, .(p_sm = median(paid_oz)), by = .(alt, store_id, month)]
p_a  <- tx[, .(p_a  = median(paid_oz), shelf_a = median(shelf_oz),
               disc_rate = mean(on_disc)), by = alt]

# ---- 4. Promotions: display and weekly mailer by alt-store-week -------------
pm <- merge(promotions, sh[, .(product_id, alt)], by = "product_id")
pm[, display := display_location %in% as.character(1:9)]   # excludes "A" (in-shelf)
pm[, feature := mailer_location != "0"]
promo <- pm[, .(display = as.integer(any(display)), feature = as.integer(any(feature))),
            by = .(alt, store_id, week)]

# ---- 5. Choice occasions -----------------------------------------------------
# One occasion per basket; if two brands are in one basket keep the bigger spend.
occ <- tx[, .(spend = sum(sales_value)), by = .(household_id, basket_id, store_id, week,
                                                 month, transaction_timestamp, alt)]
setorder(occ, basket_id, -spend)
occ <- occ[, .SD[1], by = basket_id]
setorder(occ, household_id, transaction_timestamp)
occ[, occ_n := seq_len(.N), by = household_id]
occ[, prev_alt := shift(alt), by = household_id]
occ[, chosen_alt := alt][, alt := NULL]

alts <- sort(unique(tx$alt))
long <- occ[, .(alt = alts), by = .(household_id, basket_id, store_id, week, month,
                                     occ_n, prev_alt, chosen_alt)]
long[, choice := as.integer(alt == chosen_alt)]

long <- merge(long, p_sw, by = c("alt", "store_id", "week"), all.x = TRUE)
long <- merge(long, p_w,  by = c("alt", "week"),             all.x = TRUE)
long <- merge(long, p_sm, by = c("alt", "store_id", "month"), all.x = TRUE)
long <- merge(long, p_a[, .(alt, p_a)], by = "alt", all.x = TRUE)
long[, price_src := fifelse(!is.na(p_sw), "store-week", fifelse(!is.na(p_w), "chain-week",
                    fifelse(!is.na(p_sm), "store-month", "overall")))]
long[, price := fcoalesce(p_sw, p_w, p_sm, p_a)]   # kept for descriptives only

# Discount depth faced: average % loyalty-card discount on this brand in this
# week across OTHER shoppers' purchases (leave-one-out). Using the focal
# shopper's own purchase would make price an outcome of the choice
# (it produced a positive price coefficient in a first test).
tx[, depth := retail_disc / (sales_value + retail_disc + coupon_match_disc)]
dw <- tx[, .(d_sum = sum(depth), d_n = .N), by = .(alt, week)]
own <- tx[, .(o_sum = sum(depth), o_n = .N), by = .(alt, week, basket_id)]
long <- merge(long, dw, by = c("alt", "week"), all.x = TRUE)
long <- merge(long, own, by = c("alt", "week", "basket_id"), all.x = TRUE)
long[is.na(d_sum), `:=`(d_sum = 0, d_n = 0L)][is.na(o_sum), `:=`(o_sum = 0, o_n = 0L)]
long[, discount := fifelse(d_n - o_n > 0, (d_sum - o_sum) / (d_n - o_n), NA_real_)]
mean_depth <- tx[, .(md = mean(depth)), by = alt]
long <- merge(long, mean_depth, by = "alt")
long[, disc_missing := as.integer(is.na(discount))]
long[is.na(discount), discount := md]
long[, discount := 100 * discount]                 # in percent
long[, reg_price16 := 16 * fcoalesce(p_a, price)]  # regular-ish $ per 16 oz, by brand
long <- merge(long, promo, by = c("alt", "store_id", "week"), all.x = TRUE)
long[is.na(display), display := 0L][is.na(feature), feature := 0L]

# Loyalty / habit: did the household buy this brand on its previous shampoo trip?
long[, last_brand := as.integer(!is.na(prev_alt) & alt == prev_alt)]

long <- long[, .(household_id, basket_id, store_id, week, occ_n, alt, choice,
                 price, price_src, discount, disc_missing, reg_price16,
                 display, feature, last_brand)]
setorder(long, household_id, occ_n, alt)
saveRDS(long, "output/choice_long.rds")

# ---- 6. Descriptive summary ---------------------------------------------------
n_occ <- uniqueN(long$basket_id)
desc <- long[, .(share = sum(choice) / n_occ,
                 avg_price_oz = mean(price),
                 display_rate = mean(display),
                 feature_rate = mean(feature)), by = alt]
desc <- merge(desc, p_a, by = "alt")
desc[, tier := fifelse(alt == "PL", "Private label",
               fifelse(shelf_a >= 0.30, "Premium", fifelse(shelf_a >= 0.20, "Mid", "Value")))]
setorder(desc, -share)
fwrite(desc, "output/descriptives.csv")

info <- list(
  occasions = n_occ,
  households = uniqueN(long$household_id),
  repeat_households = long[choice == 1, .N, by = household_id][N >= 2, .N],
  coverage_of_shampoo_trips = coverage,
  price_source = prop.table(table(long$price_src)),
  period = range(transactions$transaction_timestamp)
)
saveRDS(info, "output/build_info.rds")
print(info); print(desc)
