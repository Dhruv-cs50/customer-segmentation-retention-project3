# Project 3: full analysis code (all R/ scripts in run order)
# Run with:  Rscript project3_full_code.R

# ======================= R/00_setup.R =======================
# 00_setup.R -------------------------------------------------------------
# Packages, global constants, and small helper functions used by every step.

suppressPackageStartupMessages({
  library(completejourney)  # dunnhumby Complete Journey data
  library(tidyverse)        # dplyr, tidyr, ggplot2, readr, purrr
  library(cluster)          # silhouette()
  library(factoextra)       # PCA / clustering visual helpers
  library(pROC)             # ROC curves and AUC
  library(car)              # vif()
  library(scales)
  library(patchwork)
})

SEED            <- 167
FEATURE_START   <- as.Date("2017-01-01")
HOLDOUT_START   <- as.Date("2017-10-01")   # first day of the holdout period
REFERENCE_DATE  <- HOLDOUT_START - 1       # "today" when the model is used (Sept 30)
Q3_START        <- as.Date("2017-07-01")   # used for the spending-trend feature

theme_set(theme_minimal(base_size = 12))

# Adjusted Rand Index between two partitions (1 = identical, 0 = chance)
ari <- function(a, b) {
  tab <- table(a, b)
  n   <- sum(tab)
  idx <- sum(choose(tab, 2))
  ra  <- sum(choose(rowSums(tab), 2))
  cb  <- sum(choose(colSums(tab), 2))
  expected <- ra * cb / choose(n, 2)
  (idx - expected) / ((ra + cb) / 2 - expected)
}

# Assign each row of S to its nearest k-means center
nearest_center <- function(S, centers) {
  d2 <- sapply(seq_len(nrow(centers)), function(j) colSums((t(S) - centers[j, ])^2))
  max.col(-d2, ties.method = "first")
}

# Bootstrap stability: refit k-means on 80% subsamples and compare the
# implied assignment of ALL customers with the full-data solution (ARI).
boot_stability <- function(S, k, B = 20, nstart = 25, seed = SEED) {
  set.seed(seed)
  full <- kmeans(S, k, nstart = nstart, iter.max = 100)$cluster
  map_dbl(seq_len(B), function(b) {
    i  <- sample(nrow(S), floor(0.8 * nrow(S)))
    km <- kmeans(S[i, , drop = FALSE], k, nstart = nstart, iter.max = 100)
    ari(full, nearest_center(S, km$centers))
  })
}

dollar0 <- label_dollar(accuracy = 1)
pct1    <- label_percent(accuracy = 0.1)
pct0    <- label_percent(accuracy = 1)

# ======================= R/01_data.R =======================
# 01_data.R --------------------------------------------------------------
# Load the Complete Journey tables.
#
# We use the FULL transactions table (1.47M rows, all 2,469 households) rather
# than `transactions_sample` (75,000 randomly sampled line items). With a random
# sample of line items, "no purchase in Oct-Dec" mostly means "none of this
# household's purchases happened to be sampled", so the retention outcome would
# be a sampling artifact (it falsely labels ~14% of households as non-returners
# versus ~6% in the full data).
#
# get_transactions() downloads the full table from GitHub once; we cache it.

data(demographics)
data(products)
data(campaigns)
data(campaign_descriptions)
data(coupon_redemptions)

tx_cache <- file.path("data", "transactions_full.rds")
if (file.exists(tx_cache)) {
  transactions <- readRDS(tx_cache)
} else {
  transactions <- get_transactions()
  dir.create("data", showWarnings = FALSE)
  saveRDS(transactions, tx_cache)
}

transactions <- transactions |>
  mutate(date = as.Date(transaction_timestamp))

feature_tx <- transactions |> filter(date <  HOLDOUT_START)
holdout_tx <- transactions |> filter(date >= HOLDOUT_START)

# ======================= R/02_features.R =======================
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

# ======================= R/03_pca.R =======================
# 03_pca.R ---------------------------------------------------------------
# PCA on the eight core behavioral variables. Product-mix shares are kept out
# of the PCA used for clustering (see the sensitivity check in 04_kmeans.R)
# and are used instead to profile the segments.

pca_vars <- c("log_recency", "log_frequency", "log_monetary", "log_avg_basket",
              "log_product_diversity", "spend_trend", "discount_rate",
              "coupon_basket_rate")

pca_input <- customers |> select(all_of(pca_vars))
pca_fit   <- prcomp(pca_input, center = TRUE, scale. = TRUE)

# PCA signs are arbitrary. Orient each component so that its "anchor"
# variable loads positively, which makes the names below read naturally.
pc_anchor <- c(PC1 = "log_monetary", PC2 = "coupon_basket_rate",
               PC3 = "spend_trend",  PC4 = "log_avg_basket")
for (pc in names(pc_anchor)) {
  if (pca_fit$rotation[pc_anchor[[pc]], pc] < 0) {
    pca_fit$rotation[, pc] <- -pca_fit$rotation[, pc]
    pca_fit$x[, pc]        <- -pca_fit$x[, pc]
  }
}

pc_names <- c(PC1 = "Engagement & value",
              PC2 = "Promotion sensitivity",
              PC3 = "Momentum (recent spend trend)",
              PC4 = "Big-basket, low-discount trips")

pca_variance <- tibble(
  component  = colnames(pca_fit$x),
  eigenvalue = pca_fit$sdev^2,
  prop_var   = pca_fit$sdev^2 / sum(pca_fit$sdev^2)
) |> mutate(cum_var = cumsum(prop_var))

pca_loadings <- as_tibble(pca_fit$rotation, rownames = "variable")

N_PCS <- 3   # components used for clustering (see report for justification)

pc_scores <- as_tibble(pca_fit$x) |> mutate(household_id = customers$household_id)
customers <- customers |>
  select(-any_of(paste0("PC", 1:8))) |>
  left_join(pc_scores, by = "household_id")

# ======================= R/04_kmeans.R =======================
# 04_kmeans.R ------------------------------------------------------------
# k-means on the first N_PCS principal-component scores; compare k = 2..6.

S <- as.matrix(customers |> select(all_of(paste0("PC", 1:N_PCS))))
d_S <- dist(S)

# Elbow: total within-cluster sum of squares for k = 1..8
elbow <- map_dfr(1:8, function(k) {
  set.seed(SEED)
  tibble(k = k, tot_withinss = kmeans(S, k, nstart = 50, iter.max = 100)$tot.withinss)
})

# Diagnostics for k = 2..6
k_grid <- 2:6
k_fits <- map(k_grid, function(k) { set.seed(SEED); kmeans(S, k, nstart = 50, iter.max = 100) })
names(k_fits) <- k_grid

k_diagnostics <- map_dfr(seq_along(k_grid), function(i) {
  k  <- k_grid[i]; km <- k_fits[[i]]
  st <- boot_stability(S, k, B = 20)
  tibble(k = k,
         avg_silhouette  = mean(silhouette(km$cluster, d_S)[, 3]),
         smallest_cluster = min(km$size),
         smallest_pct    = min(km$size) / nrow(S),
         cluster_sizes   = paste(sort(km$size, decreasing = TRUE), collapse = " / "),
         stability_ari   = median(st),
         stability_min   = min(st))
})

# Stability across random starts with a single start each (how much does the
# answer depend on initialization?) for the chosen k
K_FINAL <- 4
km_final <- k_fits[[as.character(K_FINAL)]]
start_ari <- map_dbl(1:20, function(s) {
  set.seed(1000 + s); ari(km_final$cluster, kmeans(S, K_FINAL, nstart = 1, iter.max = 100)$cluster)
})

# ---- Sensitivity checks -----------------------------------------------
# (a) 4 PCs instead of 3
set.seed(SEED)
km_4pc <- kmeans(as.matrix(customers |> select(PC1:PC4)), K_FINAL, nstart = 50, iter.max = 100)
ari_3pc_vs_4pc <- ari(km_final$cluster, km_4pc$cluster)

# (b) add the product-mix shares to the PCA (12 variables, 5 PCs)
mix_vars   <- c("private_share", "fresh_share", "drug_gm_share", "fuel_share")
pca_mix    <- prcomp(customers |> select(all_of(c(pca_vars, mix_vars))), scale. = TRUE)
S_mix      <- pca_mix$x[, 1:5]
set.seed(SEED)
km_mix     <- kmeans(S_mix, K_FINAL, nstart = 50, iter.max = 100)
mix_check  <- tibble(
  smallest_cluster = min(km_mix$size),
  stability_ari    = median(boot_stability(S_mix, K_FINAL, B = 20)),
  avg_silhouette   = mean(silhouette(km_mix$cluster, dist(S_mix))[, 3]),
  ari_vs_final     = ari(km_final$cluster, km_mix$cluster),
  fuel_share_small = customers |> mutate(c = km_mix$cluster) |>
    group_by(c) |> summarise(n = n(), f = mean(fuel_share)) |>
    slice_min(n, n = 1) |> pull(f)
)

# ---- Relabel clusters so numbering is reproducible ---------------------
# Cluster 1 = highest median spend ... cluster 4 = lowest.
relabel <- customers |>
  mutate(raw = km_final$cluster) |>
  group_by(raw) |> summarise(m = median(monetary)) |>
  arrange(desc(m)) |> mutate(cluster = row_number())
customers <- customers |>
  mutate(raw = km_final$cluster) |>
  left_join(relabel |> select(raw, cluster), by = "raw") |>
  select(-raw) |>
  mutate(cluster = factor(cluster))

cluster_centers <- customers |>
  group_by(cluster) |>
  summarise(across(PC1:PC3, mean), .groups = "drop")

sil_final <- silhouette(as.integer(customers$cluster), d_S)

# ======================= R/05_segments.R =======================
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

# ======================= R/06_logistic.R =======================
# 06_logistic.R ----------------------------------------------------------
# Logistic regression for P(retained = 1 | information available on Sep 30).
# Households are split 70/30 (stratified on the outcome). Model selection uses
# repeated 10-fold cross-validation on the TRAINING set only; the test set is
# used once, to evaluate the chosen model.

set.seed(SEED)
test_ids <- customers |>
  group_by(retained) |>
  slice_sample(prop = 0.30) |>
  pull(household_id)

model_df <- customers |> mutate(split = if_else(household_id %in% test_ids, "test", "train"))
train <- model_df |> filter(split == "train")
test  <- model_df |> filter(split == "test")

candidate_formulas <- list(
  "M1: RFM only" =
    retained ~ log_recency + log_frequency + log_monetary,
  "M2: All behavior + product mix" =
    retained ~ log_recency + log_frequency + log_monetary + log_avg_basket +
      log_product_diversity + spend_trend + discount_rate + coupon_basket_rate +
      private_share + fresh_share + drug_gm_share + fuel_share + log_tenure + store_count,
  "M3: M2 without log_monetary" =
    retained ~ log_recency + log_frequency + log_avg_basket +
      log_product_diversity + spend_trend + discount_rate + coupon_basket_rate +
      private_share + fresh_share + drug_gm_share + fuel_share + log_tenure + store_count,
  "M4: PC1-PC3 (clustering PCs)" =
    retained ~ PC1 + PC2 + PC3,
  "M5: All 8 PCs + product mix" =
    retained ~ PC1 + PC2 + PC3 + PC4 + PC5 + PC6 + PC7 + PC8 +
      private_share + fresh_share + drug_gm_share + fuel_share + log_tenure + store_count,
  "M6: RFM + cluster" =
    retained ~ log_recency + log_frequency + log_monetary + cluster,
  "M7: Parsimonious behavior" =
    retained ~ log_recency + log_frequency + log_avg_basket + spend_trend +
      coupon_basket_rate + store_count
)

# Repeated stratified k-fold CV on the training set: AUC (ranking) and
# log-loss (quality of the probabilities themselves; lower is better)
cv_metrics <- function(formula, data, folds = 10, repeats = 5, seed = SEED) {
  set.seed(seed)
  res <- map(seq_len(repeats), function(r) {
    fold <- integer(nrow(data))
    for (cls in 0:1) {
      idx <- which(data$retained == cls)
      fold[idx] <- sample(rep_len(seq_len(folds), length(idx)))
    }
    oof <- numeric(nrow(data))
    for (f in seq_len(folds)) {
      fit <- suppressWarnings(glm(formula, data = data[fold != f, ], family = binomial))
      oof[fold == f] <- predict(fit, data[fold == f, ], type = "response")
    }
    oof <- pmin(pmax(oof, 1e-6), 1 - 1e-6)
    c(auc = as.numeric(auc(data$retained, oof, quiet = TRUE)),
      logloss = -mean(data$retained * log(oof) + (1 - data$retained) * log(1 - oof)))
  })
  colMeans(do.call(rbind, res))
}

max_vif <- function(fit) {
  v <- tryCatch(car::vif(fit), error = function(e) NA)
  if (is.matrix(v)) v <- v[, "GVIF^(1/(2*Df))"]^2
  max(v)
}

model_comparison <- imap_dfr(candidate_formulas, function(f, name) {
  fit <- glm(f, data = train, family = binomial)
  cv  <- cv_metrics(f, train)
  tibble(model = name,
         n_terms = length(coef(fit)) - 1,
         AIC = AIC(fit),
         cv_auc = cv[["auc"]],
         cv_logloss = cv[["logloss"]],
         test_auc = as.numeric(auc(test$retained, predict(fit, test, type = "response"), quiet = TRUE)),
         max_vif = max_vif(fit))
})

# VIF detail for the "everything" model: log_monetary is (almost exactly)
# log_frequency + log_avg_basket, so the three are perfectly collinear.
fit_m2   <- glm(candidate_formulas[["M2: All behavior + product mix"]], data = train, family = binomial)
vif_m2   <- tibble(variable = names(car::vif(fit_m2)), vif = car::vif(fit_m2)) |> arrange(desc(vif))
identity_check <- with(customers, cor(log_monetary, log_frequency + log_avg_basket))

# ---- Final model --------------------------------------------------------
FINAL_MODEL <- "M1: RFM only"
final_formula <- candidate_formulas[[FINAL_MODEL]]
final_fit <- glm(final_formula, data = train, family = binomial)
vif_final <- tibble(variable = names(car::vif(final_fit)), vif = car::vif(final_fit))

final_coefs <- {
  s  <- summary(final_fit)$coefficients
  ci <- suppressMessages(confint.default(final_fit))
  tibble(term = rownames(s), estimate = s[, 1], std_error = s[, 2],
         z = s[, 3], p_value = s[, 4],
         odds_ratio = exp(s[, 1]), or_low = exp(ci[, 1]), or_high = exp(ci[, 2]))
}

test <- test |> mutate(p_hat = predict(final_fit, test, type = "response"))
roc_test <- roc(test$retained, test$p_hat, quiet = TRUE)
auc_ci   <- ci.auc(roc_test, method = "delong")

# ---- Confusion matrices at several cutoffs ----------------------------
# Positive class = retained (1). "Specificity" therefore = share of the
# non-returners that the model correctly flags, which is what marketing cares about.
youden_cut <- as.numeric(coords(roc_test, "best", best.method = "youden",
                                ret = "threshold", transpose = FALSE)[1, 1])

cutoff_metrics <- function(cut, truth = test$retained, p = test$p_hat) {
  pred <- as.integer(p >= cut)
  tp <- sum(pred == 1 & truth == 1); tn <- sum(pred == 0 & truth == 0)
  fp <- sum(pred == 1 & truth == 0); fn <- sum(pred == 0 & truth == 1)
  tibble(cutoff = cut, TP = tp, FN = fn, FP = fp, TN = tn,
         accuracy = (tp + tn) / length(truth),
         sensitivity = tp / (tp + fn),
         specificity = tn / (tn + fp),
         precision_retained = tp / (tp + fp),
         precision_churn = ifelse(tn + fn > 0, tn / (tn + fn), NA_real_),
         flagged_at_risk = (tn + fn) / length(truth))
}
cutoff_table <- map_dfr(c(0.5, 0.8, 0.9, youden_cut), cutoff_metrics) |>
  mutate(label = c("0.50 (default)", "0.80", "0.90", sprintf("%.3f (Youden)", youden_cut)))

no_info_rate <- mean(test$retained)

# ---- Calibration (test set) -------------------------------------------
calibration <- test |>
  mutate(bin = ntile(p_hat, 8)) |>
  group_by(bin) |>
  summarise(n = n(), mean_pred = mean(p_hat), observed = mean(retained),
            se = sqrt(observed * (1 - observed) / n), .groups = "drop")
brier_test <- mean((test$p_hat - test$retained)^2)
brier_null <- mean((mean(train$retained) - test$retained)^2)

# ---- Out-of-fold predictions for EVERY household ----------------------
# Used to (a) check performance by segment with more churners than the test
# set alone has, and (b) give each household an honest predicted probability
# for the budget step (no household is scored by a model that saw it).
set.seed(SEED)
fold_all <- integer(nrow(customers))
for (cls in 0:1) {
  idx <- which(customers$retained == cls)
  fold_all[idx] <- sample(rep_len(1:10, length(idx)))
}
customers$p_return <- NA_real_
for (f in 1:10) {
  fit <- glm(final_formula, data = customers[fold_all != f, ], family = binomial)
  customers$p_return[fold_all == f] <- predict(fit, customers[fold_all == f, ], type = "response")
}

segment_performance <- customers |>
  group_by(segment) |>
  summarise(customers = n(),
            non_returners = sum(retained == 0),
            observed_return = mean(retained),
            mean_predicted = mean(p_return),
            auc = if (n_distinct(retained) == 2 && min(table(retained)) >= 5)
                    as.numeric(auc(retained, p_return, quiet = TRUE)) else NA_real_,
            brier = mean((p_return - retained)^2),
            .groups = "drop")
overall_oof_auc <- as.numeric(auc(customers$retained, customers$p_return, quiet = TRUE))

# Demographic sub-sample check (selection bias)
demo_check <- customers |>
  group_by(has_demographics) |>
  summarise(households = n(), return_rate = mean(retained),
            non_returners = sum(retained == 0),
            median_monetary = median(monetary), .groups = "drop")

# ======================= R/07_budget.R =======================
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

# ======================= show_results.R =======================
# show_results.R: run the whole pipeline and print every key result to the console
options(width = 160, pillar.sigfig = 4, dplyr.summarise.inform = FALSE)
h <- function(x) cat("\n", strrep("=", 70), "\n ", x, "\n", strrep("=", 70), "\n", sep = "")
r <- function(df) print(as.data.frame(df |> mutate(across(where(is.numeric), \(v) round(v, 3)))), row.names = FALSE)

h("1. DATA")
cat("Transactions:", nrow(transactions), " Households (Jan-Sep):", nrow(customers),
    " Returned in Oct-Dec:", sprintf("%.1f%%", 100*mean(customers$retained)), "\n")
r(dept_rollup_summary)

h("2. PCA: variance explained"); r(pca_variance)
h("2. PCA: loadings (PC1-PC4)"); r(pca_loadings |> select(variable, PC1:PC4))

h("3. K-MEANS: choosing k"); r(k_diagnostics |> select(-cluster_sizes))
cat("Single-start ARI vs 50-start solution (k=4), median:", round(median(start_ari),3), "\n")
cat("ARI 3-PC vs 4-PC solution:", round(ari_3pc_vs_4pc,3), "\n")

h("4. CLUSTER PROFILES")
r(cluster_profile |> select(cluster, cluster_label, customers, median_recency, median_frequency,
  median_monetary, mean_coupon_rate, median_trend, redeemed_if_targeted, return_rate, revenue_share))
h("4. BUSINESS SEGMENTS")
r(segment_profile |> select(segment, customers, pct_customers, median_recency, median_frequency,
  median_monetary, mean_coupon_rate, median_trend, return_rate, revenue_share))

h("5. LOGISTIC REGRESSION: model comparison"); r(model_comparison)
h("5. Final model (M1: RFM) coefficients"); r(final_coefs |> select(term, estimate, p_value, odds_ratio))
cat("\nTest AUC:", round(auc_ci[2],3), " 95% CI:", round(auc_ci[1],3), "-", round(auc_ci[3],3), "\n")
h("5. Cutoffs (positive class = retained)"); r(cutoff_table |> select(label, TP, FN, FP, TN, accuracy, sensitivity, specificity, flagged_at_risk))
h("5. Calibration (test set)"); r(calibration)
h("5. Performance by segment (out-of-fold)"); r(segment_performance)
h("5. VIF, everything model (multicollinearity)"); r(vif_m2)

h("6. $1,000,000 BUDGET")
r(budget_table |> select(segment, customers, predicted_return, quarterly_spend, revenue_at_stake, allocation, pct_budget))
cat("Total:", scales::dollar(sum(budget_table$allocation)), "\n")
