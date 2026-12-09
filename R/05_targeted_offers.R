# =============================================================================
# 05_targeted_offers.R
# Alternative to a shelf-wide discount: offer the extra 20% off only to
# shopping trips where the household was unlikely to buy the brand anyway
# (e.g. a personalised loyalty-card coupon). Compares cost per incremental unit.
# =============================================================================
suppressMessages(library(data.table))

# reuse the data and helper functions defined at the top of 03_insights.R
src <- readLines("R/03_insights.R")
eval(parse(text = src[1:(grep("^# ---- 1. Segment profiles", src) - 1)]))

base <- expP()
out <- rbindlist(lapply(seq_len(J), function(j) {
  X <- Xd; X[, j] <- X[, j] + 20; on <- expP(Xd_ = X)
  p0 <- base[, j]; uplift <- on[, j] - p0
  rbindlist(lapply(c(1, 0.5, 0.3), function(cut) {
    tgt <- p0 < cut                       # target only if baseline chance < cut
    incr <- sum(uplift[tgt]); units <- sum(on[tgt, j])
    data.table(brand = labels[alts[j]],
               rule = if (cut == 1) "Everyone (shelf discount)" else paste0("Only if baseline chance < ", cut * 100, "%"),
               share_trips_targeted = mean(tgt),
               incremental_units = incr,
               pct_promoted_units_incremental = 100 * incr / units,
               cost_per_incremental_unit_x_shelf_price = 0.2 * units / incr)
  }))
}))
fwrite(out, "output/targeted_offer_simulation.csv")
print(out[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])
