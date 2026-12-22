# Write the public dataset for the blog post: one row per API call, with
# projects reduced to an anonymous number and a broad category. No project
# names, folder paths, session titles, or git branches leave the private dir.
#
# Inputs:  <private_dir>/calls.parquet, sessions.parquet, project_map.csv
# Output:  data/calls.csv (in the post folder)
#
# Run from the post folder: Rscript code/03_export_public.R

library(dplyr)
library(arrow)

private_dir <- path.expand("~/gh/staging/2026-tokens/data")

calls <- read_parquet(file.path(private_dir, "calls.parquet"))
sessions <- read_parquet(file.path(private_dir, "sessions.parquet"))
project_map <- readr::read_csv(
  file.path(private_dir, "project_map.csv"),
  show_col_types = FALSE
)

missing <- project_map |> filter(is.na(category))
if (nrow(missing) > 0) {
  stop(
    "Assign a category in project_map.csv for: ",
    paste(missing$project, collapse = ", ")
  )
}

# Anonymous ids, numbered by when each project / session first appears
sessions <- sessions |>
  left_join(select(project_map, project, category), by = "project") |>
  arrange(start) |>
  mutate(
    session = row_number(),
    project_id = match(project, unique(project))
  )

public <- calls |>
  inner_join(
    select(sessions, session_id, session, project = project_id, category),
    by = "session_id"
  ) |>
  arrange(timestamp) |>
  transmute(
    timestamp = format(timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    session,
    project,
    category,
    model,
    subagent = is_subagent,
    input,
    output,
    thinking,
    cache_write_5m,
    cache_write_1h,
    cache_read,
    web_search,
    web_fetch
  )

stopifnot(nrow(public) == nrow(calls))

dir.create("data", showWarnings = FALSE)
readr::write_csv(public, file.path("data", "calls.csv"))

message(
  "Wrote ", nrow(public), " calls, ", n_distinct(public$session),
  " sessions, ", n_distinct(public$project), " projects to data/calls.csv"
)
