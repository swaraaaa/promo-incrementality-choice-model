# Paying for Loyalty: Who Shampoo Promotions Actually Reach

**Question:** When a shampoo brand runs a promotion, is it winning new shoppers or discounting people who would have bought anyway?

Most promo reporting measures *lift*: sales during the promotion vs. before it. Lift can't tell a new buyer apart from a loyal customer who just got a discount. This project follows the same 805 households across a full year of shampoo purchases and uses a **latent-class discrete choice model** to separate three things standard lift analysis mixes together:

1. **Who the shopper is** (shopper segment and brand preference)
2. **What they bought last time** (habit)
3. **What the promotion actually changed** (discount, in-store display, weekly mailer)

## Key findings

| # | Finding | Evidence |
|---|---|---|
| 1 | **About 85% of shampoo sold on an extra 20% discount would have sold anyway.** Across the six brands, only 15% of promoted units are incremental (range 11% to 23% by brand). | Latent-class simulation; 90% intervals in `output/promo_scenarios.csv` |
| 2 | **No 20% price cut pays for itself on immediate volume.** Break-even gross margin ranges from 89% to 180% of shelf price. Counting habit carryover into the next purchase, it is still 77% to 118%. The market leader is the worst case: each incremental bottle costs 1.8 times its shelf price in discounts. | Discount handed out on all promoted units ÷ incremental units |
| 3 | **Shoppers come in two segments that respond to opposite levers.** *Value Switchers* (72%) respond to displays and mailers; a display moves them about as much as an 18% price cut (point estimate, wide interval). *Premium Habituals* (28%) show no measurable response to displays or mailers and are driven by habit. | Segment coefficients, `output/segments.csv` |
| 4 | **Habit predicts better than promotions do.** On held-out Oct to Dec data, a model with price and promotions alone predicts no better than market share. Adding "what did this household buy last time" improves fit substantially, and the segment model is best. | Out-of-sample test below |
| 5 | **Store brands are not the threat in shampoo.** Private label is 1% of shampoo spend in the same stores where it is 21% of condiments, 22% of yogurt and 89% of milk. Shampoo brands compete with each other, not with the retailer. | All 2017 transactions |
| 6 | **A standard logit overstates loyalty.** A single-segment model says one past purchase multiplies the odds of rebuying by 4.1. Once segments are separated, it is 2.8 for value shoppers: part of what looks like habit is simply stable taste. | Model comparison |

## A different approach: pay for switching, not for buying

A shelf discount goes to every shopper, including the ~85% who would have bought anyway. I simulated the same extra 20% off delivered only to trips where the household was unlikely to buy the brand (for example, a personalised loyalty-card coupon):

| Category leader (Value Leader) | Cost of each incremental unit, vs. shelf price |
|---|---|
| 20% off for everyone | 1.8x |
| 20% off only where baseline purchase chance < 50% | 1.4x |
| 20% off only where baseline purchase chance < 30% | 1.0x |

Targeting roughly halves the cost of each incremental sale for the leader, but even targeted price cuts only about break even, because shampoo shoppers respond weakly to price. The stronger levers are **displays and mailers for value shoppers** and **trial for premium brands**, where habit then drives repeat purchases (`R/05_targeted_offers.R`, `output/targeted_offer_simulation.csv`).

![Incremental vs subsidised](figures/fig1_incremental_vs_subsidised.png)

![Display response by segment](figures/fig2_display_by_segment.png)

![Private label by aisle](figures/fig3_private_label_by_aisle.png)

## Data

- **84.51° / Kroger "The Complete Journey" (2017)**, via the `completejourney` R package: one year of transactions for 2,469 frequent-shopper households, with loyalty-card discounts, coupons, and in-store display and weekly mailer flags by product, store and week.
- **Shampoo sample:** 1,916 purchase occasions by 805 households across the six largest national shampoo manufacturers (79% of all shampoo trips). 389 households bought shampoo more than once.
- Manufacturer names are anonymised in the source data, so brands are labelled by price position (Value Leader, Budget Brand, Premium Brand and so on).

| Brand | Share of purchases | Shelf price per 16 oz | Bought on discount |
|---|---|---|---|
| Value Leader | 44% | $2.20 | 40% |
| Premium Brand | 19% | $5.07 | 37% |
| Budget Brand | 14% | $1.12 | 39% |
| Promo-Heavy Mid | 10% | $4.17 | 65% |
| Mid Brand B | 8% | $3.68 | 40% |
| Mid Brand C | 5% | $3.78 | 20% |

## Method

**Choice set.** Each shampoo purchase is a choice among six brands, with the discount, display and mailer status each brand had that week.

**Discount variable (and a bias I fixed).** A first version priced each brand from purchases in the same store-week and found shoppers *preferring* higher prices. The cause: the price for the chosen brand included the shopper's own purchase, making price partly an outcome of the choice. The final model uses the **average discount depth other shoppers received on that brand that week** (leave-one-out), which removes that feedback.

**Models.**

| Model | What it adds | Log-likelihood | Parameters | BIC |
|---|---|---|---|---|
| M1 multinomial logit | discount, display, mailer | -2,938.6 | 8 | 5,937.7 |
| M2 multinomial logit | + last brand bought (habit) | -2,716.6 | 9 | 5,501.3 |
| **LC latent-class logit** | **+ 2 household segments** | **-2,661.2** | **19** | **5,466.0** |

The latent-class model is written from scratch in R (`R/02_models.R`): household-level likelihood mixing two segment-specific logits, an analytic gradient (checked against numerical derivatives) and BFGS with multiple random starts. A three-segment version produced a degenerate 2% segment and a worse BIC, so two segments were kept.

**Out-of-sample test (train Jan to Sep, test Oct to Dec, 530 purchases).**

| Model | Test log-likelihood | Hit rate |
|---|---|---|
| Market share only (benchmark) | -794.1 | 47.2% |
| M1 price + promotions | -791.8 | 47.2% |
| M2 + habit | -705.9 | 50.8% |
| LC 2 segments | **-700.7** | **52.5%** |

**Scenarios.** Using each household's estimated segment membership, I simulate every purchase occasion with and without a promotion for each brand:

- *Incremental share* = extra units ÷ all units sold on promotion
- *Source of volume* = which competitors lose the units (`output/source_of_volume_20pct_off.csv`)
- *Habit carryover*: buying a brand raises its chance on the next trip by Δ; treated as a two-state chain, each incremental purchase brings about Δ/(1−Δ) further purchases
- *Break-even gross margin* = discount paid on all promoted units ÷ (incremental units × shelf price)

**Uncertainty.** 500 parametric bootstrap draws from the latent-class covariance matrix give 90% intervals for the incremental share. The upper bound is at or below 34% for five of six brands; Mid Brand C, the smallest, is too thin to pin down.

## Limitations

- **Brand choice only, not category purchase.** The model explains which brand a shopper picks *given* they buy shampoo. It does not capture promotions that make people buy shampoo sooner (pantry loading), which would make true incrementality lower, or that grow the category, which would make it higher.
- **One retailer, one year, anonymised brands.** Results describe this chain in 2017, not the US market.
- **Discount is measured from other shoppers' loyalty-card discounts**, a proxy for the shelf promotion a shopper faced. About 29% of SKUs lack a package size; I imputed the brand's median size.
- **Display and mailer flags are store-week level** and are correlated with discounts. The premium segment's negative display coefficient is not statistically significant, so I read it as "no measurable effect", not as displays hurting sales.
- **Margins are not in the data**, so profitability is expressed as a break-even margin rather than dollars.

## Run it

```r
# R 4.3; packages: data.table, ggplot2, mlogit (tested on 1.1-1), dfidx, MASS, completejourney
Rscript run_all.R
```

```
R/00_get_data.R      download Complete Journey data
R/01_build_data.R    build household x occasion x brand choice data
R/02_models.R        MNL, habit model, latent-class model, out-of-sample test
R/03_insights.R      segments, promo scenarios, carryover, break-even, bootstrap, private label
R/04_figures.R       charts
R/05_targeted_offers.R  targeted vs shelf-wide discount simulation
output/              all result tables (CSV)
figures/             charts used above
memo.md              one-page management memo
```
