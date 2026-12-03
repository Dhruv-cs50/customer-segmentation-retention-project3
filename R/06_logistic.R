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
