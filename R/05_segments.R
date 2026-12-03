# 05_segments.R ----------------------------------------------------------
# Name the k-means clusters from their profiles, then build BUSINESS
# segments. Business segments = clusters + one rule-based overlay
# ("High-value, declining") that k-means does not isolate on its own
# because those customers still look like their cluster on most variables.

cluster_profile <- customers |>
  group_by(cluster) |>
  summarise(
    customers          = n(),
    median_recency     = median(recency),
    median_frequency   = median(frequency),
    median_monetary    = median(monetary),
    median_avg_basket  = median(avg_basket),
    median_diversity   = median(product_diversity),
    median_categories  = median(category_count),
    mean_discount_rate = mean(discount_rate),
    mean_coupon_rate   = mean(coupon_basket_rate),
    median_trend       = median(spend_trend),
    fresh_share        = mean(fresh_share),
    drug_gm_share      = mean(drug_gm_share),
    fuel_share         = mean(fuel_share),
    private_share      = mean(private_share),
    targeted_by_campaign = mean(campaigns_received > 0),
    redeemed_if_targeted = sum(coupons_redeemed > 0) / pmax(sum(campaigns_received > 0), 1),
    pct_with_demographics = mean(has_demographics),
    mean_family_size   = mean(family_size, na.rm = TRUE),
    PC1 = mean(PC1), PC2 = mean(PC2), PC3 = mean(PC3),
    return_rate        = mean(retained),
    revenue_share      = sum(monetary),
    .groups = "drop"
  ) |>
  mutate(pct_customers = customers / sum(customers),
         revenue_share = revenue_share / sum(revenue_share))

# ---- Name clusters with explicit rules (robust to cluster numbering) ----
lapsing_id <- cluster_profile$cluster[which.max(cluster_profile$median_recency)]
vip_id     <- cluster_profile$cluster[which.max(cluster_profile$median_monetary)]
promo_id   <- cluster_profile |> filter(!cluster %in% c(lapsing_id, vip_id)) |>
  slice_max(mean_coupon_rate, n = 1) |> pull(cluster)
occ_id     <- setdiff(levels(customers$cluster), c(lapsing_id, vip_id, promo_id))

cluster_names <- tibble(
  cluster = factor(c(vip_id, promo_id, occ_id, lapsing_id), levels = levels(customers$cluster)),
  cluster_label = c("VIP Loyal", "Promotion-Driven Growth",
                    "Occasional, Room to Grow", "Lapsing Low-Value")
)
cluster_profile <- cluster_profile |> left_join(cluster_names, by = "cluster")

# ---- Business overlay: high-value customers whose spending is falling --
HV_THRESHOLD    <- median(customers$monetary)   # top half of 9-month spend
DECLINE_TREND   <- -0.30   # Q3 spend roughly <54% of the average H1 quarter

segment_levels <- c("VIP Loyal", "High-Value Declining", "Promotion-Driven Growth",
                    "Occasional, Room to Grow", "Lapsing Low-Value")

customers <- customers |>
  left_join(cluster_names, by = "cluster") |>
  mutate(segment = if_else(monetary >= HV_THRESHOLD & spend_trend <= DECLINE_TREND &
                             cluster_label != "Lapsing Low-Value",
                           "High-Value Declining", cluster_label),
         segment = factor(segment, levels = segment_levels))

cluster_by_segment <- customers |> count(cluster, cluster_label, segment) |>
  pivot_wider(names_from = segment, values_from = n, values_fill = 0)

segment_profile <- customers |>
  group_by(segment) |>
  summarise(
    customers         = n(),
    median_recency    = median(recency),
    median_frequency  = median(frequency),
    median_monetary   = median(monetary),
    mean_quarterly_spend = mean(quarterly_spend),
    median_avg_basket = median(avg_basket),
    median_categories = median(category_count),
    mean_coupon_rate  = mean(coupon_basket_rate),
    mean_discount_rate = mean(discount_rate),
    median_trend      = median(spend_trend),
    h1_quarter_avg    = mean(h1_spend / 2),
    q3_spend_avg      = mean(q3_spend),
    PC1 = mean(PC1), PC2 = mean(PC2), PC3 = mean(PC3),
    targeted_by_campaign = mean(campaigns_received > 0),
    redeemed_if_targeted = sum(coupons_redeemed > 0) / pmax(sum(campaigns_received > 0), 1),
    return_rate       = mean(retained),
    revenue           = sum(monetary),
    holdout_spend_avg = mean(holdout_spend),
    .groups = "drop"
  ) |>
  mutate(pct_customers = customers / sum(customers),
         revenue_share = revenue / sum(revenue))
