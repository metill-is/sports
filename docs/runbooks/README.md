# Runbooks

Short, action-oriented responses to the pipeline's known failure modes. Each
runbook is keyed to a `pipeline_health()` check (run `/pipeline-doctor` or
`Rscript scripts/07_healthcheck.R` to see the current status), and follows the
same shape: **symptom -> diagnose -> fix -> verify**.

| Health check / symptom | Runbook |
|---|---|
| Stale odds (dormant: odds left CI on 2026-12-03) | [stale-odds.md](stale-odds.md) |
| `fit_freshness` FAIL/WARN, `divergence_drift` / `rhat_drift` / `diagnostics_store` WARN | [failed-fit.md](failed-fit.md) |
| `orphaned_bets` WARN (`bankroll` left the snapshot on 2026-12-03) | [orphaned-bet.md](orphaned-bet.md) |
| Unmapped Lengjan team name (dormant: odds left CI on 2026-12-03) | [unmapped-team-name.md](unmapped-team-name.md) |
| `decide-publish.yml` red on "Value validation" / "Schema validation" | [schema-abort.md](schema-abort.md) |
| fly.metill.is stale despite fresh `data/publish/` JSONs | [metill-platform-desync.md](metill-platform-desync.md) |
| `publish_freshness` FAIL, `publish_format` WARN | [stale-publish.md](stale-publish.md) |
| `season_resolution` FAIL (a federation season id will not resolve) | [season-restart.md](season-restart.md) |

Scheduled operations (not health checks):

| Operation | Runbook |
|---|---|
| EURO 2028 qualifying draw, 6 December 2026: odds from UEFA's groups | [euro2028-draw-night.md](euro2028-draw-night.md) |

## First principles

- **Confirm-intent before "fixing".** Several states that look like faults are
  deliberate: a basketball cell with no odds
  (`betting.mode: scrape`, no competitions wired yet) or a handball cell
  whose recommendations are never placed (`betting.mode: paper`; both
  spec 2026-09-23), the ingest backoff
  reporting "treating as off-season", and the schedule fail-open. Several
  workflow behaviours are likewise by design (publish chained from fit alone,
  with no odds on CI since 2026-12-03; the kelly_frac operational cut). Surface, don't auto-fix.
  The old "`PAUSED` = basketball/handball off-season until autumn 2026"
  reading is retired: as of 2026-09 both sports are in season and ingesting.
  See [season-restart.md](season-restart.md).
- **Never mutate the ledger by hand.** `data/decisions/ledger/` is the canonical
  money record (L1-L4). Bet parameters are frozen at write time; settlement only
  flips `settled` / `win` / `pnl`. See [orphaned-bet.md](orphaned-bet.md).
- The health check is **read-only**. Acting on a breach is a separate, deliberate
  step.
