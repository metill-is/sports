# Sports — CLAUDE.md

Bayesian sports prediction and automated betting for Icelandic football, basketball, and handball. **Consolidated monorepo** (pre-migration was four separate repos: `Sports/`, `lengjan-odds/`, `livesport-data/`, `lengjan-bets/` — all preserved under `_legacy/`).

> **Scope:** the three Icelandic leagues (`basketball_iceland`, `handball_iceland`,
> `football_iceland`) plus the World Cup pipeline (`world-cup.yml`, `R/wc-*.R`),
> dormant since the 2026 tournament (dispatch-only since 2026-09-02).
> Other non-Icelandic leagues are paused. All user-facing content is in Icelandic.
> Authoritative list: `config/leagues.yml` + `scripts/00_active_competitions.R`.

## Source registry and design

File-level annotations (e.g. which scraper covers which federation, which Stan
model is used per league) live in `R/ingest.R::ingest_league()` (the source
registry) and `config/leagues.yml::*.stan_model`. Read those for the
authoritative mapping rather than mirroring them here. End-state design:
[`docs/superpowers/specs/2026-04-24-sports-pipeline-redesign-design.md`](docs/superpowers/specs/2026-04-24-sports-pipeline-redesign-design.md);
implementation plans: [`docs/superpowers/plans/`](docs/superpowers/plans/).

## Local-only subsystem

`R/placer-*.R` (Plan 5) places bets against Lengjan via Chromote browser automation using `LENGJAN_USER` / `LENGJAN_PASS` from `.Renviron` (template at `.Renviron.example`). It is **never** executed on CI — no workflow invokes it and no GitHub Actions secret named `LENGJAN_*` is configured.

**Enforcement:** `tests/testthat/test-placer-ci-isolation.R` greps every `.github/workflows/*.yml` and fails the build if any line references `R/placer-`, `place_bets`, `preview_bets`, `placer_pipeline`, or `LENGJAN_*`.

**P1–P4 placement rules** (only-writer, actual-odds, kelly-recompute, EV reject) are preserved verbatim from `_legacy/lengjan-bets/`. See `.claude/rules/sports-betting.md` for the full statement, the ledger storage note and the DOM odds parser.

- **Real-money betting is PAUSED (owner, 2026-10-04):** football is
  `betting.mode: paper` in `config/leagues.yml`, so no league is at `auto` or
  `manual`; fits and publish continue. **Odds left CI on 2026-12-03** (owner:
  "We could remove the odds completely from CI"): no workflow scrapes odds,
  runs decide or discovery, and `02_scrape_odds.R`, `0N_discover.R` and
  `0Nc_compare_odds_sources.R` refuse to run unless
  `SPORTS_ALLOW_LENGJAN_REQUESTS=1` is set (never without the owner's word).
  The betting design comes later, when he starts it. The agent below stays loaded: it syncs and settles, and places
  nothing. To resume, remove that `mode:` line (or set `auto`) and revert the
  pause notes in `tests/testthat/test-betting-interlock.R`. Levers and
  consequences: the vault note `Sports/Knowledge/Lengjan Pipeline/betting-operations.md`.
- **Unattended placement (opt-in):** `scripts/auto_place.R` via the launchd
  agent `is.metill.sports.autoplace` (installed by `tools/install-autoplace.sh`).
  Kill switch: `touch data/AUTO_PLACE_DISABLED`. Health: the `placement_health`
  check in `/pipeline-doctor`. Run log: `~/Library/Logs/sports-autoplace.log`.
  Each enabled cycle also **settles** the ledger (`settle_ledger()` after the
  sync) and commits placements + settlements together; settlement is never on
  CI, because this machine is the ledger's canonical writer.
  **Background-git warning:** this job syncs `~/sports` (stash → pull --rebase → pop) on its own schedule and rescue-commits only the ledger, so commit other tracked generated data promptly (2026-06-11 backfill-clobber incident). The ledger's commit layers are in `.claude/rules/git-hygiene.md`.

## Quick reference

```bash
# Development
Rscript -e 'devtools::load_all()'
# UTF-8 is load-bearing: the shell exports LC_CTYPE=C, and under US-ASCII the
# HSI fixture parse silently drops its Icelandic rows -- 3 test-ingest-hsi.R
# assertions then fail (132 vs 108) on an UNCHANGED fixture. CI runners are
# UTF-8, so a C-locale failure never reproduces there.
LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript -e 'devtools::test()'

# Run the pipeline (daily driver -- one entry script per layer)
Rscript scripts/00_active_competitions.R              # write active_competitions.json
Rscript scripts/01_ingest_results.R                   # all active leagues
Rscript scripts/01_ingest_results.R --league football_iceland
Rscript scripts/03_fit.R                              # skips when results haven't moved or no upcoming games
Rscript scripts/03_fit.R --league football_iceland --sex male --force
Rscript scripts/05_publish.R
Rscript scripts/06_settle.R                           # resolve win/pnl ad hoc (auto_place.R also settles each cycle)
Rscript scripts/07_healthcheck.R                      # read-only health snapshot -> data/health/status.json (or /pipeline-doctor)
Rscript scripts/0Nc_audit_team_names.R                # LOCAL ONLY: Lengjan participant names vs team_names (no live request)
# Odds and decide (02_scrape_odds.R, 04_decide.R, 0N_discover.R,
# 0Nc_compare_odds_sources.R) are off while betting is paused; see above.
Rscript scripts/hbbb_v2_scorecard.R                   # LOCAL ONLY, monthly: handball/basketball v2 against production + Lengjan (its Lengjan prices end on 2026-12-03, when odds left CI) -> docs/reports/<date>-hb-bb-v2-scorecard/ (run it with `ml run --`)

# Historical replay (re-fit + re-publish for any past date; football iceland only)
Rscript scripts/0Nr_replay.R --league football_iceland --sex male --as-of 2026-05-15
Rscript scripts/0Nr_replay.R --league football_iceland --sex male --season 2026 --per-round
Rscript scripts/0Nr_replay.R --league football_iceland --sex male --as-of 2026-05-15 --no-fit
Rscript scripts/0Nr_replay.R --league football_iceland --sex male --as-of 2026-05-15 \
        --publish-to data/publish_replay/2026-05-15/   # safe what-if (isolated tree)

# Local placer (NEVER on CI). Default is dry-run; --live opts in to placement.
Rscript scripts/place_bets.R                          # dry-run (default)
Rscript scripts/place_bets.R --live --no-confirm      # actually place: only after the slip is confirmed in chat (--live alone places nothing: under Rscript the y/n readline() returns "" and the run cancels)
Rscript scripts/preview_bets.R                        # no browser

# Rebuild sports.duckdb after fresh Parquet writes
Rscript -e 'sports::rebuild_duckdb()'

# Query any table via DuckDB
Rscript -e '
con <- DBI::dbConnect(duckdb::duckdb(), "sports.duckdb", read_only = TRUE)
print(DBI::dbGetQuery(con, "SELECT sport, country, COUNT(*) AS n, SUM(pnl) AS pnl FROM ledger WHERE settled GROUP BY 1,2 ORDER BY 1"))
'
```

- **Raw Lengjan odds archive (local, read-only):** `read_lengjan_archive()` reads a local copy into odds-shaped rows and never writes to `data/facts/odds/`; `scripts/0No_closing_odds.R` builds the closing-odds table from it into a git-ignored folder: [`docs/runbooks/odds-archive.md`](docs/runbooks/odds-archive.md).

### World Cup

Tournament-time manual overlay refresh (martj42 score lag), knockout
conditioning and ingest date-correction: **`/wc-refresh` skill**.

The 2027 Women's World Cup play-off (legs 1 and 5 Dec 2026) refreshes itself:
`wwc2027-playoff.yml` reads UEFA's match feed and republishes
`data/publish/world_cup/kvenna/` from the committed compact fit; the manual
fallback is `scripts/nt/wwc2027_publish_playoff.R` (header has the steps).

## metill-platform integration

`metill-is/metill-platform` polls this repo 7×/day (`pull-sports-data.yml`) and deploys fly.metill.is when the publish JSONs change semantically, so propagation takes up to a few hours; cadence and the force-refresh command are in [`docs/runbooks/metill-platform-desync.md`](docs/runbooks/metill-platform-desync.md).

## Conventions

### R package structure

- `DESCRIPTION` + `NAMESPACE` treat the monorepo as an R package — `devtools::load_all()` / `devtools::test()` are the daily drivers.
- Exports: public entry points carry `#' @export` (NAMESPACE is generated by `devtools::document()`); internal helpers are `#' @noRd`.
- `testthat` edition 3, tests in `tests/testthat/`.
- See `~/.claude/rules/r-package-conventions.md` (user-global) and `.claude/rules/r-conventions.md` (project-local).

### Column-naming convention (spec §3.3)

Internal schemas use English throughout. Canonical column names: `home_team` / `away_team` / `match_date` / `fit_date` / `scraped_at` / `placed_at` / `p` (probability) / `odds` / `odds_placed` / `kelly` / `bet_amount` / `line`. Icelandic only appears at the publish boundary (Plan 3).

### Data formats

- **Parquet** for every store in `data/` (hive-partitioned, schema-validated by `write_table()`).
- **DuckDB** (`sports.duckdb`, gitignored) gives SQL query access via views over the Parquet paths.
- **CSV** only for ingest from legacy sources during ETL.

### Stan models

[`.claude/rules/stan-conventions.md`](.claude/rules/stan-conventions.md) — `cmdstanr`, non-centred parameterisations, `generated quantities` for posterior-predictive checks.

### Model + Decide layers

[`.claude/rules/model-decide.md`](.claude/rules/model-decide.md) — `fit_league()` + `decide_league()` public entries, stake formula (Browne shrinkage × calibration × Kelly ceiling × current pool), freshness predicates, joint Kelly. Loads when working on `R/{model,decide}-*.R`, `Stan/**`, `config/{leagues,bankroll}.yml`, or `scripts/03*_fit.R` / `scripts/04_decide.R`.

### Publish layer

[`.claude/rules/publish-layer.md`](.claude/rules/publish-layer.md) — football extracts tree (since 2026-05-05), basketball/handball extracts tree (since 2026-09-04), schema features (xg_for/xpts, 9-cell team-strengths grid, preseason baseline), metill-platform consumption. Loads when working on `R/{publish,extract}-*.R`, `scripts/05_publish.R` or the publish schemas; dated design notes are in [`docs/publish-layer-design.md`](docs/publish-layer-design.md).

### Betting conventions

[`.claude/rules/sports-betting.md`](.claude/rules/sports-betting.md) — P1–P4 placement rules, K1–K6 Kelly invariants, L1–L4 ledger immutability. Loads when working on `R/{decide,placer}-*.R`, `config/{leagues,bankroll}.yml`, `scripts/{place,preview}_bets.R`.

### CI / GitHub Actions

[`.claude/rules/ci-conventions.md`](.claude/rules/ci-conventions.md) — `PKG_SYSREQS: "false"` workaround (chromote / Launchpad PPA fragility), V8 from-source rebuild (libnode ABI mismatch), `workflow_run` glob trap (workflow `name:` fields must be glob-safe), workflow inventory. Loads when editing `.github/workflows/**`.

### Settle + health layers

[`.claude/rules/settle-health.md`](.claude/rules/settle-health.md) — settle join keys,
reschedule fallback, `pipeline_health()` composition, write-boundary guards.
Loads on `R/{settle,health,storage-validate,decide-kelly}.R`,
`scripts/0{6,7}_*.R`, `.github/workflows/healthcheck.yml`.
Run `06_settle.R` **before** `04_decide.R` so `current_pool` reflects realised PnL.

### Backtest harness

[`.claude/rules/backtest.md`](.claude/rules/backtest.md) — replays historical
decisions against results (PnL/ROI/calibration). Read-only, never on CI.
Football-only by default. Loads on `R/backtest-*.R`, `scripts/0N{b,r}_*.R`,
`docs/reports/2026-backtest.qmd`.

## Git hygiene

Four CI workflows commit to `main` automatically throughout the day (`scrape-results` and `healthcheck` on cron, plus `fit` and `decide-publish`, the publish workflow, chained by `workflow_run`; `republish` and `world-cup` are dispatch-only; the odds scrape and discovery left CI on 2026-12-03), so local working trees drift quickly. The cron-collision sync pattern (stash → pull --rebase → pop), stash discipline and the ledger's always-commit layers are in [`.claude/rules/git-hygiene.md`](./.claude/rules/git-hygiene.md); branch protection and PR vs direct push are in [`docs/runbooks/git-main-branch.md`](docs/runbooks/git-main-branch.md). Operational helpers: `/sync-main` (mid-session re-alignment) and `/wrap-up-session` (end-of-session consolidation checklist).

## Skills

The pipeline skills under `.claude/skills/` (`/bet`, `/sports-update`, `/add-league`, `/wire-league`, `/place-bets`) call `scripts/0N_*.R` directly. The git-hygiene skills (`/sync-main`, `/wrap-up-session`) handle cron-collision sync and end-of-session consolidation. `/pipeline-doctor` runs the read-only health snapshot, and `/wc-refresh` (the World Cup overlay refresh) is user-invocable only (`disable-model-invocation: true`). Drift back to legacy invocations is guarded by `tests/testthat/test-skill-conventions.R`, which fails the build if any skill references `lengjan-bets/`, `lengjan-odds/`, `Sports/{sport}/{country}/`, the `--sync` flag, or the legacy `Rscript run.R --step` pattern.

**Do not add `disable-model-invocation: true` to the five pipeline skills.** They are intentionally model-invocable.

## Obsidian Output

Vault: `Metill` (MCP) / `~/Obsidian/Metill/`. Start with `load_topic` (vault `Metill`, query `sports`): it opens the strand hub `Sports/_MOC.md` (Position, Context for Claude, Connections, "Which note answers what").

- **Handoff:** `Sports/Sports Handoff.md` (current state, overwritten; `/done` routes here).
- **Session notes:** vault-root `Sessions/` with `project: sports` (there is no `Sports/Sessions/` any more).
- **Publishing to metill.is:** the contract is `Sports/Knowledge/Publish Pipeline/data-contract.md`; the metill.is sports pages are `Sports/Knowledge/Íþróttir/_MOC.md`.
- **Data sources:** `Knowledge/Data Sources/` cards for KSÍ, HSÍ, KKÍ and Baskethotel, Lengjan.
- **Betting operations (autoplace, ledger, how betting could be paused):** `Sports/Knowledge/Lengjan Pipeline/betting-operations.md`.

| Topic folder | Content |
| --- | --- |
| `Sports/Domain/` | Icelandic and English football, HSÍ handball, KKÍ basketball reference (clubs, leagues, cups) |
| `Sports/Knowledge/Sports Models/` | Bayesian model theory, Stan implementation, scoring |
| `Sports/Knowledge/Betting Optimisation/` | Kelly theory, calibration, placement rules |
| `Sports/Knowledge/Lengjan Pipeline/` | Odds via the JSON API, betting operations |
| `Sports/Knowledge/Publish Pipeline/` | Extraction layer + JSON data contract with metill-platform, WC/Mjólkurbikar notes |
| `Sports/Knowledge/Data ingest/` | KSÍ, HSÍ and Baskethotel scraping notes |
| `Sports/Knowledge/Íþróttir/` | metill.is sports pages (frontend side) |
| `Sports/Knowledge/Livesport Data/` | Dormant (historical reference) |
| `Sports/Audits/` | Dated audits (latest 2026-09-28) |

**Where knowledge goes:** what must be true at HEAD → `.claude/rules/` or `docs/` here; decisions, strategy, data-source facts, case histories and domain reference → the hub's folders in the vault; preferences and tooling gotchas → auto-memory, as one-line pointers. Never wikilink memory or rule files from the vault; cite them by absolute path.
