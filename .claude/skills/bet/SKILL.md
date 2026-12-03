---
name: bet
description: Use when generating fresh recommendations or viewing the current ones. Runs the decide layer (Kelly + portfolio + calibration) and shows the latest recommendations.
argument-hint: "[--league LEAGUE] [show]"
---

# /bet — Generate or view betting recommendations

Two modes: **show** the current recommendations, or **run** the decide layer
to generate fresh ones. Bet *placement* lives in `/place-bets`; this skill
stops short of opening a browser.

> **Paused (owner, 2026-12-03).** Odds left CI while betting is paused, so no
> fresh odds or recommendations arrive and the newest ones in
> `data/decisions/` are from before that date. Tell the user so before showing
> them. `02_scrape_odds.R` refuses to run unless
> `SPORTS_ALLOW_LENGJAN_REQUESTS=1` is set; never set it without the owner's
> word. The betting design comes later, when he starts it.

## Mode 1: Show recommendations (default, or `show`)

Display the latest recommendations from `data/decisions/recommendations/`.
The Parquet store is partitioned by `sport`, `country`, and `run_date` —
the most recent `run_date` per league is what the placer would consume.

```bash
cd /Users/brynjolfurjonsson/sports && Rscript -e '
suppressPackageStartupMessages(devtools::load_all())
sports::rebuild_duckdb()
con <- DBI::dbConnect(duckdb::duckdb(), "sports.duckdb", read_only = TRUE)
print(DBI::dbGetQuery(con, "
  SELECT sport, country, sex, match_date, home_team, away_team,
         market, outcome, line, p, odds, ev, kelly, bet_amount
  FROM recommendations r
  WHERE run_date = (SELECT MAX(r2.run_date) FROM recommendations r2
                    WHERE r2.sport = r.sport AND r2.country = r.country)
  ORDER BY ev DESC
"))
'
```

Equivalently, the placer's preview script shows the same set, deduped against
the ledger (i.e. what would actually be placed):

```bash
Rscript scripts/preview_bets.R
```

Present the table to the user.

**Paper recommendations.** Leagues below `betting.mode: manual` (see
`config/leagues.yml`) write recommendations the placer never places --
handball is `paper` since 2026-09-23 and football since 2026-10-04 (owner
pause of real-money betting). `preview_bets.R` omits them; the DuckDB
query above shows them. Label them `paper` when presenting:

```bash
cd /Users/brynjolfurjonsson/sports && Rscript -e '
suppressPackageStartupMessages(devtools::load_all(quiet = TRUE))
print(vapply(load_leagues(), betting_mode, character(1)))
'
```

A row whose `<sport>_<country>` maps to `scrape` or `paper` is a paper
recommendation.

If `recommendations/` is empty or stale, run the decide layer first
(Mode 2 below).

## Mode 2: Run the decide layer

Generate fresh recommendations. The decide layer reads the latest
`beliefs/latest/` snapshot for each (sport, country, sex), prepares odds,
runs joint Kelly + portfolio optimisation + calibration, and writes
candidates + recommendations Parquet.

Decide is fast (~seconds) and inline-safe — no detached launch needed.

```bash
Rscript scripts/04_decide.R
```

Or for a single league / sex:

```bash
Rscript scripts/04_decide.R --league football_iceland
Rscript scripts/04_decide.R --league football_iceland --sex male
```

After completion, drop into Mode 1 to display the new recommendations.

## When to use which entrypoint

| User intent                                    | Entrypoint                                    |
| ---------------------------------------------- | --------------------------------------------- |
| "Recompute recommendations against fresh odds" | `scripts/04_decide.R` (assumes fits exist)    |
| "Recompute everything end-to-end"              | `/sports-update`                              |
| "Just refresh the model fits"                  | `/sports-update fit`                   |
| "Place bets I see in the table"                | `/place-bets`                                 |

If the latest fit is older than `betting.max_age_hours` (config/leagues.yml),
decide will warn — refit first via `/sports-update fit`.

## Error handling

- **"No recommendations rows for run_date X"** → the decide layer hasn't run
  for any league yet, or all runs are filtered out by EV threshold. Run
  Mode 2.
- **"No posterior found"** → fit is missing for that league × sex. Run
  `/sports-update fit --league {key}`.
- **"Stale posterior warning"** → fit is older than `max_age_hours`. Refit
  first.
- **"No odds rows for date range"** → expected since 2026-12-03: odds are not
  scraped while betting is paused (see the note at the top).

## Reference

- Decide entrypoint: `scripts/04_decide.R` → `R/decide-pipeline.R::decide_league()`
- Sub-stages: `R/decide-{odds,kelly,portfolio,calibration}.R`
- Recommendations Parquet: `data/decisions/recommendations/sport=*/country=*/run_date=*/`
- Candidates Parquet (with stage column for debugging): `data/decisions/candidates/`
- Per-league betting config: `config/leagues.yml::{league}.betting`
- Global Kelly cap + budget: `config/bankroll.yml`
- Placement (separate skill): `/place-bets`
