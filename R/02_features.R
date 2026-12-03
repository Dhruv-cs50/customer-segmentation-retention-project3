# 02_features.R ----------------------------------------------------------
# Build one row per household from Jan 1 - Sep 30 behavior, plus the
# Oct 1 - Dec 31 outcome. Nothing from the holdout period is used as a feature.

# ---- Product roll-up ---------------------------------------------------
# ~92k products and ~6.5k manufacturers are far too granular to describe a
# shopper, so products are rolled up two ways:
#   1. department -> 5 shopping-mission groups (fresh, center-store grocery,
#      drug/general merchandise, fuel, other)
#   2. brand -> national vs. private label
dept_group_map <- function(d) case_when(
  d %in% c("GROCERY", "FROZEN GROCERY")                              ~ "Grocery",
  d %in% c("PRODUCE", "MEAT", "MEAT-PCKGD", "DELI", "SEAFOOD",
           "SEAFOOD-PCKGD", "PASTRY", "FLORAL", "SALAD BAR",
           "CHEF SHOPPE")                                            ~ "Fresh",
  d %in% c("DRUG GM", "COSMETICS", "NUTRITION", "GARDEN CENTER",
           "HOUSEWARES", "ELECT &PLUMBING", "TOYS", "PHOTO & VIDEO",
           "GM MERCH EXP", "TRAVEL & LEISURE", "AUTOMOTIVE")         ~ "Drug/GM",
  d == "FUEL"                                                        ~ "Fuel",
  TRUE                                                               ~ "Other"
)

products_rolled <- products |>
  mutate(dept_group = dept_group_map(department))

ftx <- feature_tx |>
  left_join(products_rolled |> select(product_id, department, dept_group,
                                      brand, product_category),
            by = "product_id") |>
  mutate(dept_group = replace_na(dept_group, "Other"),
         total_disc = retail_disc + coupon_disc + coupon_match_disc)

dept_rollup_summary <- ftx |>
  group_by(dept_group) |>
  summarise(departments = n_distinct(department, na.rm = TRUE),
            sales = sum(sales_value), .groups = "drop") |>
  mutate(share_of_sales = sales / sum(sales)) |>
  arrange(desc(sales))

# ---- Basket-level helpers ----------------------------------------------
basket_level <- ftx |>
  group_by(household_id, basket_id) |>
  summarise(coupon_used = any(coupon_disc > 0), .groups = "drop")

# ---- Household features ------------------------------------------------
customers <- ftx |>
  group_by(household_id) |>
  summarise(
    recency           = as.numeric(REFERENCE_DATE - max(date)),
    tenure            = as.numeric(REFERENCE_DATE - min(date)),
    frequency         = n_distinct(basket_id),
    monetary          = sum(sales_value),
    product_diversity = n_distinct(product_id),
    category_count    = n_distinct(product_category, na.rm = TRUE),
    store_count       = n_distinct(store_id),
    active_weeks      = n_distinct(week),
    discount_rate     = sum(total_disc) / sum(sales_value + total_disc),
    private_share     = sum(sales_value[brand %in% "Private"]) / sum(sales_value),
    fresh_share       = sum(sales_value[dept_group == "Fresh"])   / sum(sales_value),
    drug_gm_share     = sum(sales_value[dept_group == "Drug/GM"]) / sum(sales_value),
    fuel_share        = sum(sales_value[dept_group == "Fuel"])    / sum(sales_value),
    h1_spend          = sum(sales_value[date <  Q3_START]),
    q3_spend          = sum(sales_value[date >= Q3_START]),
    .groups = "drop"
  ) |>
  left_join(basket_level |> group_by(household_id) |>
              summarise(coupon_basket_rate = mean(coupon_used)),
            by = "household_id") |>
  mutate(
    avg_basket  = monetary / frequency,
    # Momentum: compare Q3 spend with the average quarter in H1.
    # -1 = stopped spending in Q3, 0 = flat, +1 = all spend in Q3.
    spend_trend = (q3_spend - h1_spend / 2) / (q3_spend + h1_spend / 2 + 1),
    quarterly_spend = monetary / 3   # 9 months = 3 quarters
  )

# ---- Outcome (holdout period) -----------------------------------------
holdout_summary <- holdout_tx |>
  group_by(household_id) |>
  summarise(holdout_spend = sum(sales_value),
            holdout_trips = n_distinct(basket_id), .groups = "drop")

customers <- customers |>
  left_join(holdout_summary, by = "household_id") |>
  mutate(retained      = as.integer(!is.na(holdout_spend)),
         holdout_spend = replace_na(holdout_spend, 0),
         holdout_trips = replace_na(holdout_trips, 0L))

# ---- Demographics (available for 801 households only) ------------------
demo <- demographics |>
  mutate(family_size = as.numeric(gsub("\\+", "", as.character(household_size))),
         kids        = as.numeric(gsub("\\+", "", as.character(kids_count)))) |>
  select(household_id, family_size, kids, age, income, home_ownership,
         marital_status)

customers <- customers |>
  left_join(demo, by = "household_id") |>
  mutate(has_demographics = !is.na(family_size))

# ---- Past campaign exposure and coupon redemption (Jan-Sep) -----------
# Used later as an observational proxy for marketing responsiveness.
campaigns_feature <- campaigns |>
  inner_join(campaign_descriptions, by = "campaign_id") |>
  filter(start_date < HOLDOUT_START) |>
  count(household_id, name = "campaigns_received")

redemptions_feature <- coupon_redemptions |>
  filter(redemption_date < HOLDOUT_START) |>
  count(household_id, name = "coupons_redeemed")

customers <- customers |>
  left_join(campaigns_feature,  by = "household_id") |>
  left_join(redemptions_feature, by = "household_id") |>
  mutate(campaigns_received = replace_na(campaigns_received, 0L),
         coupons_redeemed   = replace_na(coupons_redeemed, 0L))

# ---- Modeling transforms ----------------------------------------------
# Count and dollar variables are heavily right-skewed; logs keep a few
# extreme households from dominating PCA, k-means and the logistic model.
customers <- customers |>
  mutate(log_recency           = log1p(recency),
         log_frequency         = log(frequency),
         log_monetary          = log1p(monetary),
         log_avg_basket        = log1p(avg_basket),
         log_product_diversity = log(product_diversity),
         log_category_count    = log1p(category_count),
         log_tenure            = log1p(tenure))
