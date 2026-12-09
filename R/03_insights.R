# =============================================================================
# 03_insights.R
# Turn the latent-class model into business answers:
#   1. Who are the segments?
#   2. What is a display / mailer worth, in "% off" terms?
#   3. Of the shampoo sold on promotion, how much is truly incremental?
#   4. Where does incremental volume come from (which brands lose)?
#   5. Does it stick? Habit carryover into the next purchase.
#   6. Discount cost per incremental purchase (promo ROI lens)
#   7. Private label: shampoo vs grocery categories in the same stores
# =============================================================================
suppressMessages(library(data.table))
mods <- readRDS("output/models.rds")
d <- readRDS("output/choice_long.rds")
setorder(d, household_id, basket_id, alt)
alts <- mods$alts; J <- length(alts); ref <- mods$ref; asc_cols <- which(alts != ref)
u <- mods$lc_unpacked; K <- nrow(u$B)

# Readable names (manufacturers are anonymised in the source data)
labels <- c(M2296 = "Value Leader", M361 = "Budget Brand", M2350 = "Premium Brand",
            M1628 = "Promo-Heavy Mid", M5103 = "Mid Brand B", M764 = "Mid Brand C")
desc <- fread("output/descriptives.csv")
desc[, brand := labels[alt]]
price16 <- setNames(16 * desc$shelf_a, desc$alt)     # regular shelf $ per 16 oz

occ <- unique(d[, .(household_id, basket_id)])
M <- function(v) matrix(d[[v]], ncol = J, byrow = TRUE)
Xd <- M("discount"); Xs <- M("display"); Xf <- M("feature"); Xl <- M("last_brand"); Y <- M("choice")
W <- as.matrix(mods$hh_class[match(occ$household_id, household_id), paste0("p_class", 1:K), with = FALSE])

probs <- function(k, Xd, Xs, Xf, Xl) {
  b <- u$B[k, ]; asc <- numeric(J); asc[asc_cols] <- b[1:5]
  V <- sweep(b[6] * Xd + b[7] * Xs + b[8] * Xf + b[9] * Xl, 2, asc, "+")
  V <- V - apply(V, 1, max); exp(V) / rowSums(exp(V))
}
# expected choices: occasions x alts, mixing segments by each household's posterior
expP <- function(Xd_ = Xd, Xs_ = Xs, Xf_ = Xf, Xl_ = Xl)
  Reduce(`+`, lapply(1:K, function(k) W[, k] * probs(k, Xd_, Xs_, Xf_, Xl_)))
expP_seg <- function(k, Xd_ = Xd, Xs_ = Xs, Xf_ = Xf, Xl_ = Xl) W[, k] * probs(k, Xd_, Xs_, Xf_, Xl_)

# ---- 1. Segment profiles ------------------------------------------------------
seg_names <- c("Value Switchers", "Premium Habituals")
hh <- mods$hh_class
seg <- rbindlist(lapply(1:K, function(k) {
  b <- u$B[k, ]
  P0 <- probs(k, Xd, Xs * 0, Xf * 0, Xl * 0)          # no promo, no habit
  sh <- colMeans(P0); names(sh) <- alts
  data.table(segment = seg_names[k], size = u$pi[k],
             households = hh[class == k, .N],
             top_brand = labels[names(which.max(sh))],
             premium_pref_share = sh["M2350"],
             discount_coef = b[6], display_coef = b[7], feature_coef = b[8], habit_coef = b[9],
             display_worth_pct_off = b[7] / b[6], feature_worth_pct_off = b[8] / b[6],
             habit_odds_multiplier = exp(b[9]))
}))
fwrite(seg, "output/segments.csv")

# who buys each brand (share of each brand's actual purchases from each segment)
buyer_mix <- rbindlist(lapply(1:K, function(k) data.table(segment = seg_names[k], alt = alts,
  share_of_buyers = colSums(W[, k] * Y) / colSums(Y))))
buyer_mix[, brand := labels[alt]]
fwrite(buyer_mix, "output/segment_buyer_mix.csv")

# ---- 2-4, 6. Promotion scenarios per brand ----------------------------------
base <- expP()
scen <- list(
  "Extra 20% off" = function(j) { X <- Xd; X[, j] <- X[, j] + 20; expP(Xd_ = X) },
  "In-store display" = function(j) { X <- Xs; X0 <- Xs; X[, j] <- 1; X0[, j] <- 0
                                     list(on = expP(Xs_ = X), off = expP(Xs_ = X0)) },
  "Weekly mailer" = function(j) { X <- Xf; X0 <- Xf; X[, j] <- 1; X0[, j] <- 0
                                  list(on = expP(Xf_ = X), off = expP(Xf_ = X0)) })

res <- list(); steal <- list()
for (j in seq_len(J)) for (s in names(scen)) {
  out <- scen[[s]](j)
  if (is.list(out)) { on <- out$on; off <- out$off } else { on <- out; off <- base }
  q_on <- sum(on[, j]); q_off <- sum(off[, j]); incr <- q_on - q_off
  seg_incr <- sapply(1:K, function(k) {
    if (s == "Extra 20% off") { X <- Xd; X[, j] <- X[, j] + 20
      sum(expP_seg(k, Xd_ = X)[, j]) - sum(expP_seg(k)[, j])
    } else if (s == "In-store display") { X <- Xs; X0 <- Xs; X[, j] <- 1; X0[, j] <- 0
      sum(expP_seg(k, Xs_ = X)[, j]) - sum(expP_seg(k, Xs_ = X0)[, j])
    } else { X <- Xf; X0 <- Xf; X[, j] <- 1; X0[, j] <- 0
      sum(expP_seg(k, Xf_ = X)[, j]) - sum(expP_seg(k, Xf_ = X0)[, j]) }
  })
  res[[length(res) + 1]] <- data.table(alt = alts[j], scenario = s,
    units_no_promo = q_off, units_promo = q_on, incremental = incr,
    lift_pct = 100 * incr / q_off,
    pct_promo_units_incremental = 100 * incr / q_on,
    pct_promo_units_subsidised = 100 * q_off / q_on,
    incr_from_value_switchers = seg_incr[1], incr_from_premium_habituals = seg_incr[2])
  if (s == "Extra 20% off") {
    dlt <- colSums(on) - colSums(off)
    steal[[j]] <- data.table(promoted = alts[j], loser = alts[-j],
                             share_of_gain = -dlt[-j] / dlt[j])
  }
}
res <- rbindlist(res); steal <- rbindlist(steal)

# ---- 5. Habit carryover -------------------------------------------------------
# Delta_j: how much buying brand j today raises P(j) on the NEXT shampoo trip.
# Treating that as a two-state chain, each incremental purchase today brings
# Delta + Delta^2 + ... = Delta / (1 - Delta) extra future purchases.
carry <- rbindlist(lapply(seq_len(J), function(j) {
  X1 <- Xl * 0; X1[, j] <- 1; X0 <- Xl * 0; X0[, (j %% J) + 1] <- 1   # last = j vs last = another brand
  delta <- mean(expP(Xl_ = X1)[, j] - expP(Xl_ = X0)[, j])
  data.table(alt = alts[j], delta = delta, future_per_incremental = delta / (1 - delta))
}))
res <- merge(res, carry, by = "alt")
res[, incremental_incl_carryover := incremental * (1 + future_per_incremental)]

# Discount cost lens (only for the price promotion): discount $ handed out on
# ALL promoted units, per incremental unit, in units of the brand's shelf price.
res[, shelf_price16 := price16[alt]]
res[scenario == "Extra 20% off", `:=`(
  discount_cost = 0.20 * shelf_price16 * units_promo,
  cost_per_incr_unit = 0.20 * shelf_price16 * units_promo / incremental,
  cost_per_incr_unit_with_carryover = 0.20 * shelf_price16 * units_promo / incremental_incl_carryover)]
res[, cost_per_incr_unit_x_price := cost_per_incr_unit / shelf_price16]
res[, brand := labels[alt]]
fwrite(res, "output/promo_scenarios.csv")
steal[, `:=`(promoted_brand = labels[promoted], loser_brand = labels[loser])]
fwrite(steal, "output/source_of_volume_20pct_off.csv")

# ---- Uncertainty: parametric bootstrap from the latent-class covariance -----
# 500 draws of all model parameters; recompute % of promoted units that are
# incremental (extra 20% off) and segment display effects. Posterior segment
# weights are held fixed (approximation).
set.seed(42)
draws <- MASS::mvrnorm(500, mods$lc$par, mods$lc_vcov)
unpack <- function(theta) { B <- matrix(theta[1:(K * 9)], nrow = K, byrow = TRUE)
  g <- c(0, theta[(K * 9 + 1):(K * 9 + K - 1)]); list(B = B, pi = exp(g) / sum(exp(g))) }
u_hat <- u
boot <- rbindlist(lapply(seq_len(nrow(draws)), function(r) {
  u <<- unpack(draws[r, ])
  b0 <- expP()
  out <- data.table(draw = r, alt = alts, pct_incr = sapply(seq_len(J), function(j) {
    X <- Xd; X[, j] <- X[, j] + 20; on <- expP(Xd_ = X); 100 * (sum(on[, j]) - sum(b0[, j])) / sum(on[, j]) }))
  out[, `:=`(disp_pct_off_value = u$B[1, 7] / u$B[1, 6], disp_pct_off_prem = u$B[2, 7] / u$B[2, 6])]
  out
}))
u <- u_hat
ci <- boot[, .(pct_incr_lo = quantile(pct_incr, 0.05), pct_incr_hi = quantile(pct_incr, 0.95)), by = alt]
res <- merge(res, ci, by = "alt", all.x = TRUE)
res[scenario != "Extra 20% off", `:=`(pct_incr_lo = NA, pct_incr_hi = NA)]
all_incr <- boot[, .(pooled = 100 * mean(pct_incr)), by = draw]   # simple average across brands
seg_ci <- boot[alt == alts[1], .(value_display_pct_off = quantile(disp_pct_off_value, c(.05, .5, .95)))]
fwrite(res, "output/promo_scenarios.csv")
fwrite(data.table(stat = c("p05", "p50", "p95"), seg_ci), "output/display_worth_ci.csv")

# ---- 7. Private label share: shampoo vs other aisles, same stores ------------
load("data_raw/products.rda"); pr <- as.data.table(products)
tx <- as.data.table(readRDS("data_raw/transactions.rds"))
cats <- c("HAIR CARE PRODUCTS", "MAKEUP AND TREATMENT", "ORAL HYGIENE PRODUCTS",
          "SOAP - LIQUID & BAR", "CONDIMENTS/SAUCES", "CRACKERS/MISC BKD FD", "YOGURT",
          "FLUID MILK PRODUCTS", "CHEESE", "FROZEN PIZZA", "BAG SNACKS", "COLD CEREAL")
pl <- merge(tx, pr[product_category %in% cats], by = "product_id")[,
  .(pl_spend_share = sum(sales_value[brand == "Private"]) / sum(sales_value),
    spend = sum(sales_value)), by = .(category = product_category)]
sh_pl <- merge(tx, pr[product_type == "SHAMPOO"], by = "product_id")[,
  .(category = "SHAMPOO (subset of hair care)",
    pl_spend_share = sum(sales_value[brand == "Private"]) / sum(sales_value), spend = sum(sales_value))]
pl <- rbind(pl, sh_pl)[order(pl_spend_share)]
fwrite(pl, "output/private_label_by_category.csv")

# ---- Print headline numbers ---------------------------------------------------
options(width = 200)
print(seg)
print(ci); print(seg_ci)
print(res[, .(brand, scenario, lift_pct = round(lift_pct, 1),
              pct_incr = round(pct_promo_units_incremental, 1),
              from_value = round(incr_from_value_switchers, 1), from_prem = round(incr_from_premium_habituals, 1),
              carry = round(future_per_incremental, 2),
              cost_x_price = round(cost_per_incr_unit_x_price, 2))][order(scenario, brand)])
print(steal[, .(promoted_brand, loser_brand, share_of_gain = round(share_of_gain, 2))])
print(buyer_mix[, .(brand, segment, share_of_buyers = round(share_of_buyers, 2))])
print(pl)
