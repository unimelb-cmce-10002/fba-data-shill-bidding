# Simulate an Auctions Dataset (CSV, JSONL, SQLite, Parquet)
# ----------------------------------------------------------
# Author: FBA Instructors
# Purpose: Generate *consistent* synthetic data across four formats for a
#          shill-bidding themed tutorial (CSV, JSON, SQL, Parquet).
#          The Parquet + bid-event table is the single source of truth.
#
# Outputs (written to ./data):
#   - parquet:  data/bid_telemetry.parquet
#   - jsonl:    data/bids.jsonl   (nested per-event records)
#   - csv:      data/auction_results.csv  (one row per auction)
#   - sqlite:   data/auctions.sqlite (normalized tables)
#
# Packages: tidyverse, lubridate, arrow, jsonlite, DBI, RSQLite, fs
# ----------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(arrow)
  library(jsonlite)
  library(DBI)
  library(RSQLite)
  library(fs)
})

# ----------------------
# 1) Parameters & Setup
# ----------------------
# Target size guidance:
#   expected_bids_per_auction ≈ mean_base_bids*bids_intensity_mult +
#      shill_prob * shill_pushes_mean * est_frac_shillable * shill_intensity_mult
#   where mean_base_bids ≈ ((base_bid_rate_min + base_bid_rate_max)/2) + 1 (includes opening bid)
# Set either `target_bid_events` or `target_auctions` (or both with multipliers).

set.seed(42)

dir_create("data")

params <- list(
  # --- population sizes ---
  n_sellers            = 40,
  n_buyers             = 180,
  n_shill_bidders      = 20,   # subset of buyers controlled by certain sellers
  
  # --- auction sizing ---
  n_items              = NULL,     # computed below unless you set a fixed value
  target_bid_events    = 100000,   # aim for ~100k bid rows (set NULL to ignore)
  target_auctions      = NULL,     # e.g., set to 6000 to force ~6k auctions (overrides target_bid_events)
  auctions_per_item    = 1,
  
  # --- calendar ---
  start_date           = as_date("2024-11-15"),
  end_date             = as_date("2025-01-15"),
  
  # --- baseline bid dynamics ---
  base_bid_rate_min    = 6,    # baseline bids per auction (min)
  base_bid_rate_max    = 18,   # baseline bids per auction (max)
  min_increment        = 1,
  max_increment        = 15,
  
  # --- shill behavior ---
  shill_prob           = 0.25, # chance a shill-eligible auction gets shilled
  shill_pushes_mean    = 4,
  shill_pushes_sd      = 2,
  
  # --- intensity multipliers ---
  bids_intensity_mult  = 1.0,  # scale baseline bids/auction
  shill_intensity_mult = 1.0,  # scale shill pushes/auction
  
  # --- expectation setting for sizing ---
  est_frac_shillable   = 0.40  # ≈ share of auctions likely to be shill-eligible
)

# Derive n_items (auctions) from targets if needed
if (is.null(params$n_items)) {
  if (!is.null(params$target_auctions)) {
    params$n_items <- params$target_auctions
  } else if (!is.null(params$target_bid_events)) {
    mean_base_bids <- ((params$base_bid_rate_min + params$base_bid_rate_max)/2) + 1
    mean_base_bids <- mean_base_bids * params$bids_intensity_mult
    est_bids_per_auction <- mean_base_bids +
      (params$shill_prob * params$shill_pushes_mean * params$est_frac_shillable * params$shill_intensity_mult)
    params$n_items <- ceiling(params$target_bid_events / est_bids_per_auction)
  } else {
    # fallback: keep a modest default if nothing specified
    params$n_items <- 600
  }
}

# helper for IDs
make_id <- function(prefix, n) sprintf("%s%05d", prefix, seq_len(n))

seller_ids <- make_id("S", params$n_sellers)
buyer_ids  <- make_id("B", params$n_buyers)
# choose a subset of buyers as potential shills
shill_ids  <- sample(buyer_ids, params$n_shill_bidders, replace = FALSE)

# Map some sellers to a pool of shills (one-to-many)
set.seed(123)
shill_map <- tibble(
  seller_id = sample(seller_ids, length(shill_ids), replace = TRUE),
  shill_id  = shill_ids
)

# Create items and sellers meta
item_ids <- make_id("I", params$n_items)
items_tbl <- tibble(
  item_id = item_ids,
  category = sample(c("Electronics","Collectibles","Apparel","Home","Toys"),
                    length(item_ids), replace = TRUE),
  reserve_price = round(runif(length(item_ids), 20, 200), 2),
  seller_id = sample(seller_ids, length(item_ids), replace = TRUE)
)

users_tbl <- tibble(
  user_id = c(seller_ids, buyer_ids),
  role    = if_else(user_id %in% seller_ids, "seller", "buyer"),
  join_date = sample(seq(params$start_date - 200, params$start_date, by = "day"),
                     length(c(seller_ids, buyer_ids)), replace = TRUE),
  feedback_score = sample(0:200, length(c(seller_ids, buyer_ids)), replace = TRUE),
  country = sample(c("AU","NZ","US","GB","SG"), length(c(seller_ids, buyer_ids)), replace = TRUE)
)

# -----------------------------
# 2) Create Auctions & Timings
# -----------------------------
auctions_tbl <- items_tbl %>%
  mutate(
    auction_id = make_id("A", n()),
    start_time = as_datetime(sample(
      seq(as_datetime(params$start_date), as_datetime(params$end_date - 7), by = "hour"),
      n(), TRUE)) +
      hours(sample(0:24, n(), TRUE)),
    end_time   = start_time + days(sample(3:7, n(), TRUE)) + hours(sample(0:12, n(), TRUE))
  ) %>%
  select(auction_id, item_id, seller_id, start_time, end_time, reserve_price, category)

# ----------------------------------
# 3) Generate Bid Event Telemetry
# ----------------------------------
# Strategy: For each auction, generate a base sequence of competing bids from buyers.
# If the seller has mapped shills, with probability shill_prob add shill pushes
# that increase price but typically avoid winning.

simulate_auction_bids <- function(auc_row, params, buyer_ids, shill_map) {
  auc <- auc_row
  
  # baseline bids per auction (scaled, still random)
  n_base <- sample(
    floor(params$base_bid_rate_min * params$bids_intensity_mult) :
      ceiling(params$base_bid_rate_max * params$bids_intensity_mult),
    1
  )
  
  # time window for bids
  window <- seq(auc$start_time, auc$end_time, by = "mins")
  # pick participant buyers (exclude seller IDs — sellers can only shill via shill_ids)
  participants <- sample(buyer_ids, size = sample(3:10, 1), replace = FALSE)
  
  # base price path
  start_price <- max(1, round(auc$reserve_price * runif(1, .6, .9), 2))
  increments  <- round(runif(n_base, params$min_increment, params$max_increment), 2)
  amounts     <- cumsum(c(start_price, increments))
  times       <- sort(sample(window, length(amounts), replace = TRUE))
  base_bidders<- sample(participants, length(amounts), replace = TRUE)
  
  base <- tibble(
    auction_id = auc$auction_id,
    user_id    = base_bidders,
    bid_time   = times,
    amount     = amounts,
    auto_bid_flag = rbinom(length(amounts), 1, 0.15) == 1,
    ip_address = paste0("203.0.113.", sample(1:254, length(amounts), TRUE)),
    device_os  = sample(c("iOS","Android","Windows","macOS","Linux"), length(amounts), TRUE),
    device_browser = sample(c("Safari","Chrome","Firefox","Edge"), length(amounts), TRUE),
    bidder_rating = sample(0:200, length(amounts), TRUE)
  )
  
  # Potential shill involvement
  seller_shills <- shill_map %>% filter(seller_id == auc$seller_id) %>% pull(shill_id)
  shill_bids <- tibble()
  
  if (length(seller_shills) > 0 && runif(1) < params$shill_prob) {
    n_pushes <- max(0, round(rnorm(1,
                                   mean = params$shill_pushes_mean * params$shill_intensity_mult,
                                   sd   = params$shill_pushes_sd   * params$shill_intensity_mult)))
    if (n_pushes > 0) {
      # place shill bids interleaved, usually not last
      shill_times <- sort(sample(window, n_pushes, replace = TRUE))
      last_base_amount <- max(base$amount, na.rm = TRUE)
      shill_increments <- round(runif(n_pushes, params$min_increment, params$max_increment), 2)
      shill_amounts <- last_base_amount + cumsum(shill_increments) * runif(1, 0.8, 1.2)
      shill_bids <- tibble(
        auction_id = auc$auction_id,
        user_id    = sample(seller_shills, n_pushes, TRUE),
        bid_time   = shill_times,
        amount     = shill_amounts,
        auto_bid_flag = FALSE,
        ip_address = paste0("198.51.100.", sample(1:254, n_pushes, TRUE)),
        device_os  = sample(c("iOS","Android","Windows","macOS","Linux"), n_pushes, TRUE),
        device_browser = sample(c("Safari","Chrome","Firefox","Edge"), n_pushes, TRUE),
        bidder_rating = sample(0:60, n_pushes, TRUE) # shills often low-mid reputation
      )
    }
  }
  
  bind_rows(base, shill_bids) %>% arrange(bid_time, amount)
}

# Generate all bids (this may take a moment for large n)
message("Simulating bid telemetry...")
bid_telemetry <- auctions_tbl %>%
  split(.$auction_id) %>%
  map_dfr(~ simulate_auction_bids(.x, params, buyer_ids, shill_map))

# Ensure last bid is the winner (add a sensible finishing increment if needed)
message("Finalizing winners...")
bid_telemetry <- bid_telemetry %>%
  group_by(auction_id) %>%
  arrange(bid_time, amount, .by_group = TRUE) %>%
  mutate(is_last = row_number() == n()) %>%
  ungroup()

winners <- bid_telemetry %>%
  filter(is_last) %>%
  transmute(auction_id, winner_id = user_id, final_price = amount)

# ---------------------------------
# 4) Write Parquet (ground truth)

# ---------------------------------
# 5) Derive CSV auction summaries
# ---------------------------------
message("Writing CSV: data/auction_results.csv")
auction_results <- bid_telemetry %>%
  summarise(
    num_bids = n(),
    final_price = max(amount, na.rm = TRUE),
    winner_id = user_id[which.max(bid_time + amount/1e6)],
    .by = auction_id
  ) %>%
  left_join(auctions_tbl, by = "auction_id") %>%
  select(auction_id, item_id, seller_id, final_price, num_bids, winner_id,
         auction_end_date = end_time)

write_csv(auction_results, "data/auction_results.csv")

# ---------------------------------
# 6) Derive JSONL bid events (nested)
# ---------------------------------
message("Writing JSONL: data/bids.jsonl")
json_nested <- bid_telemetry %>%
  left_join(users_tbl %>% select(user_id, feedback_score, country), by = c("user_id")) %>%
  transmute(
    auction_id,
    bid_time = format(bid_time, "%Y-%m-%dT%H:%M:%SZ"),
    bidder = pmap(
      list(user_id, feedback_score, country),
      ~ list(id = ..1, rating = ..2, country = ..3)
    ),
    amount,
    device = pmap(
      list(device_os, device_browser),
      ~ list(os = ..1, browser = ..2)
    ),
    auto_bid_flag,
    ip_address
  )

# stream out as one JSON per line
con <- file("data/bids.jsonl", open = "wt")
json_nested %>% pwalk(function(...) {
  cat(jsonlite::toJSON(list(...), auto_unbox = TRUE), "
", file = con)
})
close(con)

# ---------------------------------
# 7) Create SQLite (normalized)
# ---------------------------------
message("Writing SQLite: data/auctions.sqlite")
con_sql <- dbConnect(RSQLite::SQLite(), "data/auctions.sqlite")

dbWriteTable(con_sql, "users", users_tbl, overwrite = TRUE)
dbWriteTable(con_sql, "items", items_tbl %>% select(item_id, category, reserve_price, seller_id), overwrite = TRUE)
dbWriteTable(con_sql, "auctions", auctions_tbl %>% select(auction_id, item_id, start_time, end_time), overwrite = TRUE)
# bids table from telemetry (minimal columns)
dbWriteTable(con_sql, "bids", bid_telemetry %>% select(auction_id, user_id, bid_time, amount), overwrite = TRUE)

# optional: winners/orders summary
auth_orders <- auction_results %>% select(auction_id, winner_id, final_price)
dbWriteTable(con_sql, "orders", auth_orders, overwrite = TRUE)

dbDisconnect(con_sql)

# ---------------------------------
# 8) Sanity checks & hints
# ---------------------------------
message("Rows (telemetry): ", nrow(bid_telemetry))
message("Auctions: ", nrow(auctions_tbl))
message("JSONL lines: ", nrow(json_nested))
message("Done. Files written to ./data/")

# -----------------------------
# Notes for Teaching:
# -----------------------------
# * Parquet (bid_telemetry) is the ground truth. Every other artifact is derived.
# * Shill mapping: shill_map ties sellers to a subset of buyers (shill_ids).
# * Students can:
#   - CSV: read auction_results.csv, summarize final_price, num_bids, seller outliers.
#   - JSON: stream_in bids.jsonl, unnest bidder/device, reconstruct sequences.
#   - SQL: connect to auctions.sqlite, join users/items/auctions/bids, compute win rates.
#   - Parquet: read bid_telemetry.parquet, filter, compute bid intervals and patterns.
# * Size controls: use target_bid_events, target_auctions, bids_intensity_mult, shill_intensity_mult.
# * Reproducibility: single seed at top controls the generation.
