# Claude Code tokens in 2026: working notes

Handoff for the draft post `index.qmd` (`draft: true`). Not rendered by the site:
`_quarto.yml` only renders `blog/**/*.qmd`. **Nothing here is committed yet. Don't
commit until John says to.**

## Goal

How many tokens did I use with Claude Code in 2026 (my subscription), what would
that cost at Claude API list prices, and how does it break down by type of
project (research, teaching, software, websites, writing, service, misc)? Analysis in R.

## Pipeline

Run from this folder, in order. Steps 01–04 read private local files; 05 and
`index.qmd` read only the public `data/`.

| Script | Reads | Writes |
|---|---|---|
| `code/01_parse_transcripts.R` | `~/.claude/projects/**/*.jsonl`, `~/.alkaline/emaki/archive/claude/**/*.jsonl` | private `calls.parquet` |
| `code/02_projects.R` | `calls.parquet`, `~/.alkaline/emaki/search.db` | private `sessions.parquet`, `project_map.csv` |
| `code/03_export_public.R` | the private files above | `data/calls.csv` |
| `code/04_backfill.R` | private files, `~/.claude/history.jsonl`, `~/.claude/stats-cache.json` | private `history_project_map.csv`; `data/prompts_daily.csv`, `data/backfill_daily.csv` |
| `code/05_api_cost.R` (+ `code/prices.R`) | `data/calls.csv`, `data/backfill_daily.csv` | `data/prices.csv`, `data/usage_2026.csv` |
| `index.qmd` | `data/*.csv`, `code/prices.R` | the post |

Private dir: `~/gh/staging/2026-tokens/data/` (outside every repo). It holds real
project names, folder paths and the two hand-edited category maps.

```sh
for s in 01_parse_transcripts 02_projects 03_export_public 04_backfill 05_api_cost; do
  Rscript code/$s.R
done
quarto preview index.qmd   # drafts render blank in a normal site build
```

## Privacy rules (from John)

- No project names, folder paths, session titles or git branches in the post or
  `data/`. Projects are anonymous numbers plus one of seven categories.
- Categories are set by hand in the two private CSVs. 03 and 04 stop with an
  error if a project or folder has no category, so new work can't leak through
  unlabeled.
- After any change, grep `data/` for `/Users`, `jhelvy`, and project names
  before publishing.

## Data sources and decisions

- **Transcripts (exact).** One `message.usage` per API call. Each call is logged
  2–4 times (one line per content block), so rows are deduped by `message.id`.
  Claude Code deletes transcripts after 30 days, so they only exist from
  emaki's archive onward: Aug 9 – Dec. They cover 22% of August prompts and
  97–100% from September on. Don't touch `cleanupPeriodDays`, because emaki
  handles retention.
- **Projects.** emaki's project name, with sessions in subfolders merged into
  the enclosing project. `~`, `~/gh`, `~/Downloads` and `~/gh/teaching` never
  absorb other projects.
- **Stats cache (Jan–May).** `~/.claude/stats-cache.json` has per-model totals
  for the days it saw: ~70% of Jan–May prompt days, and none in Mar or Jun–Aug.
  It counts every call about twice. The factors come from the Sep 12 – Oct 8
  overlap with the transcripts: input 1.98, output 2.26, cache write 1.93,
  cache read 2.01. Totals are divided by them. All Claude 4.x usage predates
  the transcripts, so the cache's totals split cleanly by model.
- **Categories.** research, teaching, software, websites, writing, service,
  misc. John reviewed both maps on 2026-12-21. `service` (added then) covers
  peer reviews, conference program work, committees and budget tools. The
  post's `plotColors` sets the order and colors; a new category needs an entry
  there.
- **Estimates.** Prompts from `history.jsonl` with no other source, multiplied
  by tokens per prompt for each model, taken from the nearest measured period:
  - Jan–May: the stats-cache days (0.39M tokens per prompt).
  - Jun onward: the transcripts from Aug 9 – Sep 30 (1.24M per prompt). This
    is the "central" scenario.
  - The "alt" scenario uses the Jan–May rate for Jun–Aug instead.
- **Prices.** `code/prices.R`: current list prices from
  platform.claude.com/docs/en/about-claude/pricing, retrieved 2026-12-20,
  applied to all of 2026. Cache reads cost 0.05× input on Opus 5.5 and Sonnet
  5.5, 0.025× on Fable 5.1, and 0.1× on the rest. The Haiku 5.5 tier for
  prompts over 100K tokens is applied per call. The data has no fast-mode
  calls and no web searches. The backfill has only total cache writes, so it
  uses the transcripts' 1-hour share (about 98%).

## Current numbers (2026-12-21, after second category pass)

- All of 2026: 3.8B tokens and **$2,824** at API prices (central). The alt
  scenario gives 2.6B tokens and $2,060.
- Transcripts, Aug 9 – Dec 20: 11,801 calls, 177 sessions, 69 projects,
  1.68B tokens, $1,002. Cache reads are 96% of tokens.
- Cost by token type: cache writes 42%, cache reads 41%, output 17%.
- Jun–Aug is the biggest and least certain block: 91% estimated, 1.82B tokens
  ($1,489) central vs 0.69B ($732) alt. **Decision (John, 2026-12-21):** leave
  it as a rough estimate and say so in the text. The post has a paragraph after
  `fig-2026-tokens` that does this, with numbers computed inline (`summer` in
  the setup chunk). Keep that caveat when writing the prose.

## TODO

1. **Write the prose.** Use `/jp-write`. Every `<!-- TODO -->` in `index.qmd`
   needs text: intro, where the data come from, why tokens per prompt tripled
   between spring and fall, takeaways. A draft June–August caveat paragraph is
   already in place; polish it but keep the point. Also fill in the YAML `description` and
   add an `image:` for the listing.
2. **Compare with the subscription.** What plan and monthly price did John pay
   in 2026? Add it beside the API-equivalent cost (TODO at the end of the cost
   section).
3. **Optional extras:**
   - Hour-of-day or weekday patterns (`calls.csv` has UTC timestamps).
   - Subagent share.
   - Cost per session.
   - A `charts/` PNG export if images are needed for the listing or social
     posts.
4. **Before publishing:** rerun the whole pipeline, run the privacy grep, set
   `draft: false`, and render. Then commit the post folder plus
   `_freeze/blog/2026-12-20-claude-code-tokens/`, but only when John asks.

## Gotchas

- `calls.parquet` has a `path` column (the transcript file). Drop it before
  joining on folders. 04 already does this.
- `fparse()` returns an unnested list for a file with a single usage line. 01
  handles it.
- A few emaki `*.gen1.jsonl` generation copies have corrupt, truncated lines.
  01 skips them (12 lines) and logs the count.
- Dates in the post use America/New_York. `calls.csv` timestamps are UTC.
