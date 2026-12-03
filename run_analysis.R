# run_analysis.R ---------------------------------------------------------
# Runs the full pipeline in order and writes the key tables to output/.
# Usage (from the project root):  Rscript run_analysis.R

steps <- c("00_setup.R", "01_data.R", "02_features.R", "03_pca.R",
           "04_kmeans.R", "05_segments.R", "06_logistic.R", "07_budget.R")
for (s in steps) {
  message("Running R/", s)
  source(file.path("R", s))
}

dir.create("output", showWarnings = FALSE)
write_csv(customers |> select(household_id, recency:quarterly_spend, retained,
                              holdout_spend, family_size, PC1:PC3, cluster,
                              cluster_label, segment, p_return),
          "output/customer_features_segments.csv")
write_csv(cluster_profile,   "output/cluster_profile.csv")
write_csv(segment_profile,   "output/segment_profile.csv")
write_csv(k_diagnostics,     "output/k_diagnostics.csv")
write_csv(model_comparison,  "output/model_comparison.csv")
write_csv(budget_table,      "output/budget_allocation.csv")
message("Done. Tables written to output/.")
