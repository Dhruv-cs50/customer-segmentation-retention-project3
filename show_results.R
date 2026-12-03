# show_results.R: run the whole pipeline and print every key result to the console
suppressMessages(for (s in sprintf("R/%s", c("00_setup.R","01_data.R","02_features.R","03_pca.R",
     "04_kmeans.R","05_segments.R","06_logistic.R","07_budget.R"))) source(s))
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
