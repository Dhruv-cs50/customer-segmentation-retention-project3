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
