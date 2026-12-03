# 07_budget.R ------------------------------------------------------------
# Evidence for the $1,000,000 allocation, and the allocation itself.
#
# Scale note: the dunnhumby panel is ~2,500 households, a sample of the
# retailer's customer base. Dollars are allocated to SEGMENTS on the
# assumption that segment shares in the panel reflect the full base; the
# panel tells us relative investment intensity, not literal dollars per
# panel household.

TOTAL_BUDGET <- 1e6

vip_q  <- segment_profile$mean_quarterly_spend[segment_profile$segment == "VIP Loyal"]
promo_q <- segment_profile$mean_quarterly_spend[segment_profile$segment == "Promotion-Driven Growth"]
occ_q  <- segment_profile$mean_quarterly_spend[segment_profile$segment == "Occasional, Room to Grow"]

budget_evidence <- customers |>
  group_by(segment) |>
  summarise(customers         = n(),
            predicted_return  = mean(p_return),
            observed_return   = mean(retained),
            quarterly_spend   = mean(quarterly_spend),
            revenue_9m        = sum(monetary),
            h1_quarter_avg    = mean(h1_spend / 2),
            q3_spend          = mean(q3_spend),
            redeemed_if_targeted = sum(coupons_redeemed > 0) / pmax(sum(campaigns_received > 0), 1),
            .groups = "drop") |>
  mutate(
    pct_customers   = customers / sum(customers),
    revenue_share   = revenue_9m / sum(revenue_9m),
    # Expected next-quarter revenue = P(return) x typical quarterly spend
    expected_q4_rev = customers * predicted_return * quarterly_spend,
    # Revenue lost if the segment simply does not return (binary churn)
    churn_rev_at_risk = customers * (1 - predicted_return) * quarterly_spend,
    # The main lever in this data is spend level, not return/no-return.
    # Quarterly revenue at stake: what a realistic move would be worth.
    revenue_at_stake = case_when(
      segment == "VIP Loyal"                ~ 0.05 * customers * quarterly_spend,   # a 5% slip in a huge base
      segment == "High-Value Declining"     ~ customers * pmax(h1_quarter_avg - q3_spend, 0), # recover H1 run-rate
      segment == "Promotion-Driven Growth"  ~ customers * (vip_q - quarterly_spend),          # move toward VIP level
      segment == "Occasional, Room to Grow" ~ customers * (promo_q - quarterly_spend),        # move to next tier
      segment == "Lapsing Low-Value"        ~ customers * (occ_q - quarterly_spend)           # reactivate to next tier
    ),
    stake_basis = case_when(
      segment == "VIP Loyal"                ~ "5% of current spend (protect)",
      segment == "High-Value Declining"     ~ "Gap from H1 run-rate to Q3",
      segment == "Promotion-Driven Growth"  ~ "Gap to VIP spend level",
      segment == "Occasional, Room to Grow" ~ "Gap to Promotion-Driven level",
      segment == "Lapsing Low-Value"        ~ "Gap to Occasional level"
    )
  )

# ---- The allocation (a judgment call informed by the evidence above) ----
allocation <- tribble(
  ~segment,                    ~allocation, ~marketing_action,
  "VIP Loyal",                     200000, "Loyalty recognition: early access, personalized non-discount offers, service perks. Avoid blanket coupons.",
  "High-Value Declining",          170000, "Personalized win-back: outreach within 2 weeks of a detected drop, offers on the categories they stopped buying.",
  "Promotion-Driven Growth",       230000, "Targeted coupons in adjacent categories to build basket breadth; cap discount depth to protect margin.",
  "Occasional, Room to Grow",      280000, "Frequency builders: digital trip-based offers, fresh-department trials, test several low-cost creatives.",
  "Lapsing Low-Value",              50000, "Automated low-cost email/app reminders and one reactivation offer; no expensive channels.",
  "Measurement & experimentation",  70000, "Randomized holdout groups, campaign tracking, uplift modeling after the first wave."
)

budget_table <- allocation |>
  left_join(budget_evidence |> mutate(segment = as.character(segment)), by = "segment") |>
  mutate(pct_budget = allocation / TOTAL_BUDGET,
         intensity_index = if_else(is.na(pct_customers), NA_real_,
                                   (allocation / sum(allocation[!is.na(pct_customers)])) / pct_customers))

stopifnot(sum(allocation$allocation) == TOTAL_BUDGET)

# Back-test (NOT available on Oct 1; shown only as a sanity check):
# what each segment actually spent in Oct-Dec with no special campaign.
backtest <- customers |>
  group_by(segment) |>
  summarise(h1_quarter_avg = mean(h1_spend / 2), q3_spend = mean(q3_spend),
            q4_actual = mean(holdout_spend), observed_return = mean(retained),
            .groups = "drop")
