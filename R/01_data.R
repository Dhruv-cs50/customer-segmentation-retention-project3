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
