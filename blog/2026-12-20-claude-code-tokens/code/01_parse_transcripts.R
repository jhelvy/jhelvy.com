# Parse Claude Code session transcripts into one row per API call.
#
# Sources (same jsonl format, overlapping sessions):
#   ~/.claude/projects/                 live transcripts (pruned after 30 days)
#   ~/.alkaline/emaki/archive/claude/   emaki archive (kept indefinitely)
#
# Claude Code writes one line per content block, so a single API call shows up
# 2-4 times with identical usage. Lines are deduplicated by message.id, which
# also removes the overlap between the two sources.
#
# Output: <private_dir>/calls.parquet
# This file holds folder paths, so it stays outside the blog repo; only
# 03_export_public.R writes anything into the post folder.
#
# Run from the post folder: Rscript code/01_parse_transcripts.R

library(dplyr)
library(purrr)
library(RcppSimdJson)
library(arrow)

private_dir <- path.expand("~/gh/staging/2026-tokens/data")

sources <- c(
  claude = path.expand("~/.claude/projects"),
  emaki = path.expand("~/.alkaline/emaki/archive/claude")
)

files <- imap(sources, \(dir, src) {
  tibble(
    source = src,
    path = list.files(dir, pattern = "\\.jsonl$", recursive = TRUE, full.names = TRUE)
  )
}) |>
  list_rbind()

# JSON pointers to pull from each assistant line
fields <- c(
  msg_id = "/message/id",
  request_id = "/requestId",
  uuid = "/uuid",
  timestamp = "/timestamp",
  session_id = "/sessionId",
  agent_id = "/agentId",
  is_sidechain = "/isSidechain",
  cwd = "/cwd",
  git_branch = "/gitBranch",
  version = "/version",
  entrypoint = "/entrypoint",
  effort = "/effort",
  model = "/message/model",
  input = "/message/usage/input_tokens",
  output = "/message/usage/output_tokens",
  cache_write = "/message/usage/cache_creation_input_tokens",
  cache_read = "/message/usage/cache_read_input_tokens",
  cache_write_5m = "/message/usage/cache_creation/ephemeral_5m_input_tokens",
  cache_write_1h = "/message/usage/cache_creation/ephemeral_1h_input_tokens",
  thinking = "/message/usage/output_tokens_details/thinking_tokens",
  web_search = "/message/usage/server_tool_use/web_search_requests",
  web_fetch = "/message/usage/server_tool_use/web_fetch_requests",
  service_tier = "/message/usage/service_tier",
  speed = "/message/usage/speed"
)

parse_file <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  # Cheap text filter before parsing: only assistant lines carry usage
  lines <- lines[
    grepl('"usage"', lines, fixed = TRUE) &
      grepl('"type":"assistant"', lines, fixed = TRUE)
  ]
  if (length(lines) == 0) {
    return(NULL)
  }
  # A few archived files contain truncated (corrupt) lines; drop them
  valid <- map_lgl(lines, \(x) isTRUE(jsonlite::validate(x)))
  if (!all(valid)) {
    bad_lines <<- bad_lines + sum(!valid)
    lines <- lines[valid]
    if (length(lines) == 0) {
      return(NULL)
    }
  }
  parsed <- fparse(
    lines,
    query = fields,
    query_error_ok = TRUE,
    on_query_error = NA,
    max_simplify_lvl = "vector"
  )
  # fparse returns one list per line (but drops that level for a single line)
  if (length(lines) == 1) {
    parsed <- list(parsed)
  }
  # Turn into columns
  cols <- map(names(fields), \(f) {
    vals <- map(parsed, \(row) row[[f]])
    vals <- map(vals, \(v) if (is.null(v) || length(v) == 0) NA else v)
    unlist(vals)
  })
  names(cols) <- names(fields)
  as_tibble(cols)
}

bad_lines <- 0
message("Parsing ", nrow(files), " transcript files...")
raw <- files |>
  mutate(rows = map(path, parse_file, .progress = TRUE)) |>
  filter(!map_lgl(rows, is.null)) |>
  tidyr::unnest(rows)

token_cols <- c(
  "input", "output", "cache_write", "cache_read", "cache_write_5m",
  "cache_write_1h", "thinking", "web_search", "web_fetch"
)

calls <- raw |>
  filter(model != "<synthetic>") |>
  mutate(
    call_id = coalesce(msg_id, request_id, uuid),
    is_subagent = coalesce(as.logical(is_sidechain), FALSE) |
      grepl("/subagents/", path, fixed = TRUE),
    across(all_of(token_cols), \(x) coalesce(as.numeric(x), 0))
  ) |>
  # Keep one row per API call; prefer the emaki copy, then the largest usage
  arrange(call_id, desc(source == "emaki"), desc(output)) |>
  distinct(call_id, .keep_all = TRUE) |>
  mutate(
    timestamp = as.POSIXct(timestamp, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  ) |>
  select(
    call_id, session_id, agent_id, is_subagent, timestamp, cwd, git_branch,
    model, all_of(token_cols), effort, service_tier, speed, version,
    entrypoint, source, path
  ) |>
  arrange(timestamp)

dir.create(private_dir, showWarnings = FALSE, recursive = TRUE)
write_parquet(calls, file.path(private_dir, "calls.parquet"))

message(
  "Corrupt lines skipped: ", bad_lines, "\n",
  "Raw usage lines: ", nrow(raw), "\n",
  "Unique API calls: ", nrow(calls), "\n",
  "Sessions: ", n_distinct(calls$session_id), "\n",
  "Date range: ", format(min(calls$timestamp)), " to ", format(max(calls$timestamp))
)
