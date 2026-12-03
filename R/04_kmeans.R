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
