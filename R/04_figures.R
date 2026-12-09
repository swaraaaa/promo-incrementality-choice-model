# =============================================================================
# 04_figures.R  -  charts for the README and memo
# =============================================================================
suppressMessages({library(data.table); library(ggplot2)})
res <- fread("output/promo_scenarios.csv")
pl  <- fread("output/private_label_by_category.csv")

ink <- "#191919"; ink2 <- "#666666"; grid <- "#e6e6e6"
blue <- "#257de0"; orange <- "#f47230"; gray <- "#c9c9c9"
theme_clean <- theme_minimal(base_size = 12) +
  theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = grid, linewidth = 0.4),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(colour = ink2, size = 11),
        plot.caption = element_text(colour = ink2, size = 9, hjust = 0),
        legend.position = "top", legend.justification = "left",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.title.position = "plot", plot.caption.position = "plot")

# ---- Fig 1: incremental vs would-have-bought-anyway (extra 20% off) ---------
f1 <- res[scenario == "Extra 20% off", .(brand, incr = pct_promo_units_incremental,
                                          lo = pct_incr_lo, hi = pct_incr_hi)]
f1[, brand := factor(brand, levels = brand[order(incr)])]
long1 <- rbind(f1[, .(brand, part = "New purchases the promo created", pct = incr)],
               f1[, .(brand, part = "Would have bought anyway", pct = 100 - incr)])
long1[, part := factor(part, levels = c("Would have bought anyway", "New purchases the promo created"))]
p1 <- ggplot(long1, aes(x = pct, y = brand, fill = part)) +
  geom_col(width = 0.62, colour = "white", linewidth = 0.6) +
  geom_text(data = f1, aes(x = incr, y = brand, label = sprintf("%.0f%%", incr)),
            inherit.aes = FALSE, hjust = -0.25, colour = "white", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = c("Would have bought anyway" = gray,
                               "New purchases the promo created" = blue), name = NULL,
                    breaks = c("New purchases the promo created", "Would have bought anyway")) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), expand = c(0, 0)) + theme(plot.margin = margin(10, 22, 10, 10)) +
  labs(title = "A 20% price cut mostly pays shoppers who would have bought anyway",
       subtitle = "Share of shampoo units sold on an extra 20% discount that are truly incremental, by brand",
       x = NULL, y = NULL,
       caption = "Latent-class logit on 1,916 shampoo purchases by 805 households, 84.51 Complete Journey (2017).\n90% intervals for the incremental share are in output/promo_scenarios.csv.") +
  theme_clean
ggsave("figures/fig1_incremental_vs_subsidised.png", p1, width = 9, height = 4.8, dpi = 200)

# ---- Fig 2: who responds to a display ---------------------------------------
f2 <- res[scenario == "In-store display",
          .(brand, `Value Switchers (72% of shoppers)` = incr_from_value_switchers,
            `Premium Habituals (28%)` = incr_from_premium_habituals)]
f2 <- melt(f2, id.vars = "brand", variable.name = "segment", value.name = "incr")
ord <- f2[segment == "Value Switchers (72% of shoppers)"][order(incr), brand]
f2[, brand := factor(brand, levels = ord)]
p2 <- ggplot(f2, aes(x = incr, y = brand, fill = segment)) +
  geom_vline(xintercept = 0, colour = ink2, linewidth = 0.4) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66, colour = "white", linewidth = 0.5) +
  scale_fill_manual(values = c(blue, orange), name = NULL) +
  labs(title = "Displays move value shoppers, not premium shoppers",
       subtitle = "Extra purchases over the year if a brand were on display on every trip, split by shopper segment",
       x = "Change in purchases (units)", y = NULL,
       caption = "Premium-segment display effect is not statistically different from zero (z = -1.8); value-segment effect is positive (z = 2.2).") +
  theme_clean
ggsave("figures/fig2_display_by_segment.png", p2, width = 9, height = 4.8, dpi = 200)

# ---- Fig 3: private label share by aisle -------------------------------------
pl[, label := tools::toTitleCase(tolower(category))]
pl[category == "SHAMPOO (subset of hair care)", label := "Shampoo"]
pl[, label := gsub("Crackers/Misc Bkd Fd", "Crackers", label)]
pl[, label := gsub("Fluid Milk Products", "Milk", label)]
pl[, label := gsub("Soap - Liquid & Bar", "Soap", label)]
pl[, beauty := category %in% c("SHAMPOO (subset of hair care)", "HAIR CARE PRODUCTS",
                               "MAKEUP AND TREATMENT", "SOAP - LIQUID & BAR", "ORAL HYGIENE PRODUCTS")]
pl[, label := factor(label, levels = label[order(pl_spend_share)])]
p3 <- ggplot(pl, aes(x = 100 * pl_spend_share, y = label, fill = beauty)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * pl_spend_share)), hjust = -0.2, size = 3.5, colour = ink) +
  scale_fill_manual(values = c(`TRUE` = blue, `FALSE` = gray),
                    labels = c(`TRUE` = "Beauty & personal care", `FALSE` = "Food & grocery"), name = NULL, breaks = c("TRUE", "FALSE")) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Store brands barely exist in shampoo",
       subtitle = "Private label share of spend by aisle, same stores and shoppers, 2017",
       x = NULL, y = NULL, caption = "84.51 Complete Journey (2017), all transactions.") +
  theme_clean
ggsave("figures/fig3_private_label_by_aisle.png", p3, width = 9, height = 5.2, dpi = 200)
cat("figures written\n")
