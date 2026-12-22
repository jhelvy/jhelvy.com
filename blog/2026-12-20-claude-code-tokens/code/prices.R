# Claude API list prices, USD per million tokens, standard (non-batch,
# non-fast, global) rates. Source: https://platform.claude.com/docs/en/about-claude/pricing
# (retrieved 2026-12-20). These are today's prices applied to all of 2026,
# which is how I frame "what this would cost at API prices".
#
# Sourced by code/05_api_cost.R and index.qmd.

prices_retrieved <- as.Date("2026-12-20")

prices <- tibble::tribble(
  ~model,              ~input, ~cache_write_5m, ~cache_write_1h, ~cache_read, ~output,
  "claude-fable-5-1",   10,     12.50,           20,              0.25,        50,
  "claude-opus-5-5",     4,      5.00,            8,              0.20,        20,
  "claude-opus-5",       5,      6.25,           10,              0.50,        25,
  "claude-opus-4-6",     5,      6.25,           10,              0.50,        25,
  "claude-opus-4-5",     5,      6.25,           10,              0.50,        25,
  "claude-sonnet-5-5",   2,      2.50,            4,              0.10,        10,
  "claude-sonnet-4-6",   3,      3.75,            6,              0.30,        15,
  "claude-sonnet-4-5",   3,      3.75,            6,              0.30,        15,
  "claude-haiku-5-5",    0.10,   0.125,           0.20,           0.01,         0.50,
  "claude-haiku-4-5",    1,      1.25,            2,              0.10,         5
)

# Claude Haiku 5.5 charges more when a request's prompt (input + cache reads
# + cache writes) is over 100K tokens
haiku_5_5_long <- c(input = 0.50, cache_write_5m = 0.625, cache_write_1h = 1, cache_read = 0.05, output = 2.50)

# Add a cost_usd column to a data frame with one row per API call (or per
# aggregate) holding model plus input, output, cache_write_5m,
# cache_write_1h, cache_read. Set per_call = TRUE only when each row is a
# single API call, so the Haiku 5.5 long-prompt tier can be applied.
add_cost <- function(df, per_call = FALSE) {
  price_cols <- c("input", "cache_write_5m", "cache_write_1h", "cache_read", "output")
  # Stats-cache model ids carry a snapshot date (claude-opus-4-5-20251101)
  key <- sub("-\\d{8}$", "", df$model)
  unknown <- setdiff(unique(key), prices$model)
  if (length(unknown) > 0) {
    stop("No price for: ", paste(unknown, collapse = ", "))
  }
  p <- prices[match(key, prices$model), price_cols]
  if (per_call) {
    long <- key == "claude-haiku-5-5" &
      (df$input + df$cache_read + df$cache_write_5m + df$cache_write_1h) > 100000
    for (col in price_cols) {
      p[[col]][long] <- haiku_5_5_long[[col]]
    }
  }
  cost <- 0
  for (col in price_cols) {
    cost <- cost + df[[col]] * p[[col]] / 1e6
  }
  df$cost_usd <- cost
  df
}
