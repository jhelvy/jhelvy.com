# Backfill 2026 usage that the session transcripts don't cover.
#
# The transcripts (01-03) cover Aug 9 - Dec 2026, but only ~22% of August
# prompts. Everything earlier is gone, so this script rebuilds Jan 1 onward
# from two local leftovers:
#
#   ~/.claude/history.jsonl    every prompt I typed, with date + folder (no tokens)
#   ~/.claude/stats-cache.json Claude Code's /stats cache: per-model token totals
#                              (input, output, cache read, cache write) for the
#                              days it saw, which is ~70% of prompt days in
#                              Jan-May and none in Mar or Jun-Aug
#
# Each 2026 prompt gets one of three sources:
#
#   transcripts  its folder has transcript calls that day (already counted in
#                calls.csv, so nothing is added here)
#   stats_cache  it falls on a Jan-May day the stats cache covers. Those days
#                share the cache's per-model totals, split evenly per prompt.
#                The cache counts every API call twice (each call is logged
#                on several transcript lines), so totals are divided by a
#                per-token-type factor measured where the cache and the
#                transcripts overlap (Sep 12 - Oct 8: ~2.0x, 2.26x for output)
#   estimate     anything else: prompts x tokens-per-prompt, by model, from
#                the nearest period with measured usage:
#                  Jan-May          -> the stats-cache days (rate "jan_may")
#                  Jun 1 onward     -> transcripts Aug 9 - Sep 30 (rate "aug_sep")
#                The "alt" scenario swaps the two rates for Jun-Aug, as a
#                sensitivity check.
#
# Inputs (private): <private_dir>/calls.parquet, sessions.parquet
# Creates/updates (private): <private_dir>/history_project_map.csv, mapping
#   each prompt folder to a category; review it by hand (reruns keep edits)
# Outputs (public):
#   data/prompts_daily.csv   prompts per day x category x source
#   data/backfill_daily.csv  backfilled tokens per day x category x model,
#                            for scenarios "central" and "alt"
#
# Run from the post folder: Rscript code/04_backfill.R

library(dplyr)
library(tidyr)
library(purrr)
library(arrow)
library(jsonlite)

private_dir <- path.expand("~/gh/staging/2026-tokens/data")
tz <- "America/New_York"
year_start <- as.Date("2026-01-01")
transcripts_start <- as.Date("2026-08-09")
token_types <- c("input", "output", "cache_write", "cache_read")

# Prompts ------------------------------------------------------------------

prompts <- stream_in(file(path.expand("~/.claude/history.jsonl")), verbose = FALSE) |>
  as_tibble() |>
  transmute(
    date = as.Date(as.POSIXct(timestamp / 1000, origin = "1970-01-01", tz = "UTC"), tz = tz),
    path = project
  ) |>
  filter(date >= year_start)

# Categories for prompt folders (private, hand-reviewed) ----------------------

# First guess from generic folder names; edit the CSV for anything else
suggest_category <- function(path) {
  case_when(
    grepl("/teaching/|/workshops/", path) ~ "teaching",
    grepl("/research/|/sync/00_current/|/slides/|/charts/|/proposals/", path) ~ "research",
    grepl("/web/|/climateindicators/|/trackingclimateimpacts/", path) ~ "websites",
    grepl("/pkg/|/surveydown/|/keyboards/|/dotfiles|/alkaline-software/", path) ~ "software",
    grepl("/reviews/", path) ~ "service",
    grepl("/career/", path) ~ "writing",
    TRUE ~ NA_character_
  )
}

map_path <- file.path(private_dir, "history_project_map.csv")
folders <- prompts |> count(path, name = "prompts_2026")
if (file.exists(map_path)) {
  folder_map <- readr::read_csv(map_path, show_col_types = FALSE)
  new <- folders |>
    filter(!path %in% folder_map$path) |>
    mutate(category = suggest_category(path))
  if (nrow(new) > 0) {
    message("Adding ", nrow(new), " new folders to history_project_map.csv")
    folder_map <- bind_rows(folder_map, new)
    readr::write_csv(folder_map, map_path)
  }
} else {
  folder_map <- mutate(folders, category = suggest_category(path))
  readr::write_csv(folder_map, map_path)
}
missing <- folder_map |> filter(is.na(category))
if (nrow(missing) > 0) {
  stop(
    "Assign a category in ", map_path, " for ", nrow(missing), " folders: ",
    paste(head(missing$path, 10), collapse = ", ")
  )
}
prompts <- prompts |>
  left_join(select(folder_map, path, category), by = "path")

# Which prompts the transcripts already cover ------------------------------

calls <- read_parquet(file.path(private_dir, "calls.parquet")) |>
  mutate(date = as.Date(timestamp, tz = tz))
sessions <- read_parquet(file.path(private_dir, "sessions.parquet"))

# Session start folder per call (calls$path is the transcript file, so drop it)
calls <- calls |>
  select(-path) |>
  left_join(select(sessions, session_id, folder = cwd), by = "session_id")

covered <- calls |>
  distinct(date, path = folder) |>
  mutate(covered = TRUE)

# Stats cache ----------------------------------------------------------------

sc <- fromJSON(path.expand("~/.claude/stats-cache.json"), simplifyVector = FALSE)

stats_days <- map_chr(sc$dailyActivity, "date") |> as.Date()

model_usage <- imap(sc$modelUsage, \(x, model) {
  tibble(
    model = model,
    input = x$inputTokens,
    output = x$outputTokens,
    cache_write = x$cacheCreationInputTokens,
    cache_read = x$cacheReadInputTokens
  )
}) |>
  list_rbind()

# Per-day per-model totals exist only for Sep-Oct; for each model, the share
# of its cumulative total NOT in those days is its pre-transcript usage
daily_model <- map(sc$dailyModelTokens, \(x) {
  tibble(date = as.Date(x$date), model = names(x$tokensByModel), tokens = unlist(x$tokensByModel))
}) |>
  list_rbind()

model_usage <- model_usage |>
  mutate(total = input + output + cache_write + cache_read) |>
  left_join(
    daily_model |> group_by(model) |> summarise(recent = sum(tokens)),
    by = "model"
  ) |>
  mutate(pre_share = 1 - coalesce(recent, 0) / total)

# Double-counting factor, per token type, from models used only in the
# overlap window (stats cache vs deduplicated transcripts, same UTC days)
overlap_models <- model_usage |> filter(pre_share < 1e-6)
overlap_tx <- calls |>
  mutate(date = as.Date(timestamp)) |>
  semi_join(daily_model, by = c("date", "model")) |>
  filter(model %in% overlap_models$model) |>
  summarise(across(all_of(token_types), sum))
inflation <- overlap_models |>
  summarise(across(all_of(token_types), sum)) |>
  pivot_longer(everything(), names_to = "type", values_to = "stats") |>
  left_join(
    pivot_longer(overlap_tx, everything(), names_to = "type", values_to = "tx"),
    by = "type"
  ) |>
  mutate(factor = stats / tx)
message(
  "Stats-cache inflation factors: ",
  paste(sprintf("%s %.2f", inflation$type, inflation$factor), collapse = ", ")
)

stats_tokens <- model_usage |>
  filter(pre_share > 0) |>
  mutate(across(all_of(token_types), \(x) x * pre_share)) |>
  select(model, all_of(token_types)) |>
  pivot_longer(all_of(token_types), names_to = "type", values_to = "tokens") |>
  left_join(select(inflation, type, factor), by = "type") |>
  mutate(tokens = tokens / factor) |>
  select(-factor)

# Assign each prompt a source -------------------------------------------------

prompts <- prompts |>
  left_join(covered, by = c("date", "path")) |>
  mutate(
    source = case_when(
      coalesce(covered, FALSE) ~ "transcripts",
      date < transcripts_start & date %in% stats_days ~ "stats_cache",
      TRUE ~ "estimate"
    ),
    period = if_else(date < as.Date("2026-06-01"), "jan_may", "jun_dec")
  ) |>
  select(-covered)

prompts_daily <- prompts |>
  count(date, category, source, name = "prompts")

# Tokens per prompt, by model and type ----------------------------------------

n_stats_prompts <- sum(prompts$source == "stats_cache")
rate_jan_may <- stats_tokens |>
  mutate(per_prompt = tokens / n_stats_prompts) |>
  select(model, type, per_prompt)

aug_sep <- prompts |>
  filter(source == "transcripts", date <= as.Date("2026-09-30"))
aug_sep_calls <- calls |>
  semi_join(distinct(aug_sep, date, path), by = c("date", "folder" = "path"))
rate_aug_sep <- aug_sep_calls |>
  group_by(model) |>
  summarise(across(all_of(token_types), sum)) |>
  pivot_longer(all_of(token_types), names_to = "type", values_to = "tokens") |>
  mutate(per_prompt = tokens / nrow(aug_sep)) |>
  select(model, type, per_prompt)

message(
  "Tokens per prompt: Jan-May ", round(sum(rate_jan_may$per_prompt) / 1e6, 2),
  "M, Aug-Sep ", round(sum(rate_aug_sep$per_prompt) / 1e6, 2), "M"
)

# Build backfill rows ----------------------------------------------------------

spread_rate <- function(prompt_counts, rate) {
  prompt_counts |>
    cross_join(rate) |>
    mutate(tokens = prompts * per_prompt) |>
    select(-per_prompt, -prompts) |>
    pivot_wider(names_from = type, values_from = tokens, values_fill = 0)
}

stats_rows <- prompts |>
  filter(source == "stats_cache") |>
  count(date, category, name = "prompts") |>
  spread_rate(rate_jan_may) |>
  mutate(source = "stats_cache")

estimate_counts <- prompts |>
  filter(source == "estimate") |>
  count(date, period, category, name = "prompts")

estimate_rows <- function(scenario) {
  later_rate <- if (scenario == "central") rate_aug_sep else rate_jan_may
  bind_rows(
    estimate_counts |> filter(period == "jan_may") |> select(-period) |> spread_rate(rate_jan_may),
    estimate_counts |> filter(period == "jun_dec") |> select(-period) |> spread_rate(later_rate)
  ) |>
    mutate(source = "estimate", scenario = scenario)
}

backfill <- bind_rows(
  mutate(stats_rows, scenario = "central"),
  mutate(stats_rows, scenario = "alt"),
  estimate_rows("central"),
  estimate_rows("alt")
) |>
  mutate(across(all_of(token_types), \(x) coalesce(x, 0))) |>
  filter(input + output + cache_write + cache_read > 0) |>
  select(scenario, date, category, source, model, all_of(token_types)) |>
  arrange(scenario, date, category, model)

dir.create("data", showWarnings = FALSE)
readr::write_csv(prompts_daily, file.path("data", "prompts_daily.csv"))
readr::write_csv(
  mutate(backfill, across(all_of(token_types), round)),
  file.path("data", "backfill_daily.csv")
)

backfill |>
  filter(scenario == "central") |>
  group_by(source) |>
  summarise(tokens_m = round(sum(input + output + cache_write + cache_read) / 1e6)) |>
  print()
prompts |> count(source) |> print()
