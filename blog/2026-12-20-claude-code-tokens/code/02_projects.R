# Assign each session to a project.
#
# Project = emaki's project name for the session (~/.alkaline/emaki/search.db).
# A session whose folder sits inside another emaki project's folder is merged
# into that parent project (e.g. EDA/2026-Fall/class/10-trends -> EDA 2026-Fall).
# Generic parent folders (home, ~/gh, ~/Downloads, ~/gh/teaching) never absorb
# other projects.
#
# Inputs:  <private_dir>/calls.parquet (from 01_parse_transcripts.R)
# Outputs: <private_dir>/sessions.parquet  one row per session with its project
#          <private_dir>/project_map.csv   one row per project; fill in the
#                                          `category` column by hand
#
# Both outputs hold real project names and paths, so they stay outside the
# blog repo. project_map.csv is only created if missing, so manual edits
# survive reruns; new projects are appended to it with an empty category.

library(dplyr)
library(purrr)
library(arrow)
library(DBI)

private_dir <- path.expand("~/gh/staging/2026-tokens/data")
map_path <- file.path(private_dir, "project_map.csv")

home <- path.expand("~")
containers <- file.path(home, c("", "gh", "Downloads", "gh/teaching")) |>
  sub(pattern = "/$", replacement = "")

calls <- read_parquet(file.path(private_dir, "calls.parquet"))

con <- dbConnect(
  RSQLite::SQLite(),
  path.expand("~/.alkaline/emaki/search.db"),
  flags = RSQLite::SQLITE_RO
)
emaki <- dbGetQuery(
  con,
  "select session_id, project as emaki_project, cwd as emaki_cwd
   from sources where agent = 'claude-code'"
)
dbDisconnect(con)

# Session start folder: emaki's record, else the first cwd seen in the calls
sessions <- calls |>
  arrange(timestamp) |>
  group_by(session_id) |>
  summarise(first_cwd = first(cwd), start = min(timestamp), .groups = "drop") |>
  left_join(distinct(emaki, session_id, .keep_all = TRUE), by = "session_id") |>
  mutate(
    cwd = coalesce(emaki_cwd, first_cwd),
    # Sessions emaki didn't index (its own "explain" runs) get a folder name
    emaki_project = coalesce(
      emaki_project,
      if_else(grepl("/.emaki/run/explain", cwd, fixed = TRUE), "emaki-explain", NA),
      tolower(basename(cwd))
    )
  )

# One folder per emaki project (the shortest one if a project has several)
roots <- sessions |>
  group_by(emaki_project) |>
  summarise(root = cwd[which.min(nchar(cwd))], .groups = "drop") |>
  filter(!root %in% containers)

# Nearest enclosing project folder (excluding the session's own project)
parent_project <- function(dir, own) {
  hits <- roots |>
    filter(emaki_project != own, startsWith(paste0(dir, "/"), paste0(root, "/")))
  if (nrow(hits) == 0) {
    return(own)
  }
  hits$emaki_project[which.max(nchar(hits$root))]
}

sessions <- sessions |>
  mutate(project_raw = map2_chr(cwd, emaki_project, parent_project))

# Clean names: drop emaki's 6-hex disambiguation suffix; if two projects then
# share a name, prefix each with its parent folder (EDA/MADD 2026-fall, ...)
names_tbl <- roots |>
  filter(emaki_project %in% sessions$project_raw) |>
  bind_rows(
    sessions |>
      filter(!project_raw %in% roots$emaki_project) |>
      distinct(emaki_project = project_raw, root = cwd)
  ) |>
  distinct(emaki_project, .keep_all = TRUE) |>
  mutate(project = sub("-[0-9a-f]{6}$", "", emaki_project)) |>
  group_by(project) |>
  mutate(
    project = if (n() > 1) {
      paste(tolower(basename(dirname(root))), project, sep = "-")
    } else {
      project
    }
  ) |>
  ungroup()

sessions <- sessions |>
  left_join(
    select(names_tbl, project_raw = emaki_project, project, project_root = root),
    by = "project_raw"
  ) |>
  select(session_id, project, project_root, cwd, emaki_project, start)

write_parquet(sessions, file.path(private_dir, "sessions.parquet"))

# Project map for manual review --------------------------------------------

summary <- calls |>
  left_join(select(sessions, session_id, project), by = "session_id") |>
  group_by(project) |>
  summarise(
    sessions = n_distinct(session_id),
    calls = n(),
    output_m = round(sum(output) / 1e6, 2),
    .groups = "drop"
  ) |>
  left_join(distinct(sessions, project, project_root), by = "project") |>
  arrange(project_root)

if (file.exists(map_path)) {
  existing <- readr::read_csv(map_path, show_col_types = FALSE)
  new <- summary |>
    filter(!project %in% existing$project) |>
    mutate(category = NA_character_)
  if (nrow(new) > 0) {
    message("Adding ", nrow(new), " new projects to project_map.csv")
    readr::write_csv(bind_rows(existing, new), map_path)
  }
} else {
  readr::write_csv(
    mutate(summary, category = NA_character_),
    map_path
  )
}

message(
  n_distinct(sessions$session_id), " sessions in ",
  n_distinct(sessions$project), " projects"
)
