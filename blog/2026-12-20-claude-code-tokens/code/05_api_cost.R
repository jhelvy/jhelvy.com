# Combine measured (transcripts) and backfilled usage into one 2026 table and
# price it at current Claude API list prices (code/prices.R).
#
# Reads only public files, so anyone can rerun it from the post folder:
#   data/calls.csv          one row per API call, Aug 9 - Dec (01-03)
#   data/backfill_daily.csv stats-cache + estimated usage (04)
# Writes:
#   data/prices.csv         the price table used
#   data/usage_2026.csv     tokens and cost per day x category x model x
#                           source, for scenarios "central" and "alt"
#
# The backfill only knows total cache writes, not the 5-minute / 1-hour
# split. It's priced with the 1-hour share measured in the transcripts
# (~98%), since Claude Code mostly writes 1-hour cache entries.
#
# Run from the post folder: Rscript code/05_api_cost.R

library(dplyr)
library(readr)

source(file.path("code", "prices.R"))

tz <- "America/New_York"

calls <- read_csv(file.path("data", "calls.csv"), show_col_types = FALSE)
backfill <- read_csv(file.path("data", "backfill_daily.csv"), show_col_types = FALSE)

share_1h <- with(calls, sum(cache_write_1h) / sum(cache_write_5m + cache_write_1h))

measured <- calls |>
  add_cost(per_call = TRUE) |>
  mutate(date = as.Date(lubridate::ymd_hms(timestamp), tz = tz)) |>
  group_by(date, category, model) |>
  summarise(
    across(c(input, output, cache_write_5m, cache_write_1h, cache_read, cost_usd), sum),
    .groups = "drop"
  ) |>
  mutate(source = "transcripts")

backfilled <- backfill |>
  mutate(
    cache_write_5m = cache_write * (1 - share_1h),
    cache_write_1h = cache_write * share_1h
  ) |>
  select(-cache_write) |>
  add_cost()

usage <- bind_rows(
  mutate(measured, scenario = "central"),
  mutate(measured, scenario = "alt"),
  backfilled
) |>
  select(
    scenario, date, category, source, model, input, output,
    cache_write_5m, cache_write_1h, cache_read, cost_usd
  ) |>
  mutate(
    across(c(input, output, cache_write_5m, cache_write_1h, cache_read), round),
    cost_usd = round(cost_usd, 4)
  ) |>
  arrange(scenario, date, category, model)

write_csv(mutate(prices, retrieved = prices_retrieved), file.path("data", "prices.csv"))
write_csv(usage, file.path("data", "usage_2026.csv"))

usage |>
  group_by(scenario, source) |>
  summarise(
    tokens_b = round(sum(input + output + cache_write_5m + cache_write_1h + cache_read) / 1e9, 2),
    cost_usd = round(sum(cost_usd)),
    .groups = "drop"
  ) |>
  print()
usage |>
  group_by(scenario) |>
  summarise(
    tokens_b = round(sum(input + output + cache_write_5m + cache_write_1h + cache_read) / 1e9, 2),
    cost_usd = round(sum(cost_usd))
  ) |>
  print()
