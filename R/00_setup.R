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
