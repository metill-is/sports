# The automatic refresh of the 2027 Women's World Cup play-off forecast:
# R/nt-wwc2027-auto.R, scripts/nt/wwc2027_auto_playoff.R and
# .github/workflows/wwc2027-playoff.yml. Feeds under fixtures/wwc2027/ are
# UEFA's match feed trimmed to the fields read: round 2 as listed on
# 27 November 2026, round 1 as finished in October 2026, and round 2 with
# simulated finished legs in round 1's shape.

fx <- function(name) {
  jsonlite::read_json(test_path("fixtures", "wwc2027", name), simplifyVector = FALSE)
}
ties_path <- here::here("data", "wc", "structure", "wwc2027_playoff_round2.csv")
fit_path <- here::here("data", "wc", "wwc2027", "playoff_fit.rds")
unplayed <- function() {
  t <- wwc2027_read_ties(ties_path)
  t$leg1_goals_a <- NA_integer_
  t$leg1_goals_b <- NA_integer_
  t$winner <- NA_character_
  t
}

test_that("the listed round 2 parses into 16 unplayed legs, the ties the right way round", {
  legs <- wwc2027_uefa_legs(fx("uefa_round2_upcoming.json"))
  expect_equal(nrow(legs), 16L)
  expect_true(all(legs$status == "UPCOMING"))
  expect_equal(sum(legs$leg == 1L), 8L)
  expect_true(all(is.na(legs$goals_home)))
  ties <- unplayed()
  # Nothing is finished: only the kick-off dates are filled, for every tie.
  dated <- wwc2027_apply_results(ties, legs)
  expect_true(all(dated$leg1_date == "2026-12-01"))
  expect_true(all(dated$leg2_date == "2026-12-05"))
  same <- setdiff(names(ties), c("leg1_date", "leg2_date"))
  expect_identical(dated[same], ties[same])
  expect_identical(wwc2027_apply_results(dated, legs), dated)
  # Every UEFA name is the ties table's (martj42) spelling.
  expect_setequal(c(legs$home, legs$away), c(ties$team_a, ties$team_b))
})

test_that("round 1 as it finished: the 90-minute score, and the winner after extra time and penalties", {
  r1 <- fx("uefa_round1_finished.json")
  expect_equal(nrow(wwc2027_uefa_legs(r1)), 0L) # not round 2
  legs <- wwc2027_uefa_legs(r1, round = "WEQ Play-offs Round 1")
  expect_equal(nrow(legs), 32L)
  # Poland v Belgium, 13 October 2026: 2-1 after 90, 3-2 after extra time,
  # Poland on penalties (the extra-time match in nt_extra_time_matches()).
  pb <- legs[legs$home == "Poland" & legs$away == "Belgium", ]
  expect_equal(pb$leg, 2L)
  expect_equal(c(pb$goals_home, pb$goals_away), c(2L, 1L))
  expect_equal(c(pb$total_home, pb$total_away), c(3L, 2L))
  expect_equal(c(pb$pens_home, pb$pens_away), c(4L, 3L))
  expect_identical(pb$reason, "WIN_ON_PENALTIES")
  expect_identical(pb$date, "2026-10-13")
  expect_identical(pb$winner, "Poland")
  ties <- data.frame(
    team_a = "Belgium", team_b = "Poland", leg1_goals_a = NA_integer_,
    leg1_goals_b = NA_integer_, winner = NA_character_
  )
  out <- wwc2027_apply_results(ties, legs[legs$home %in% c("Belgium", "Poland") & legs$away %in% c("Belgium", "Poland"), ])
  expect_equal(c(out$leg1_goals_a, out$leg1_goals_b), c(1L, 0L))
  expect_identical(out$winner, "Poland")
  # Second leg with Poland at home: 3-2 after extra time (Belgium 2), 3-3 on
  # aggregate, Poland 4-3 on penalties.
  expect_equal(c(out$leg2_goals_a, out$leg2_goals_b), c(2L, 3L))
  expect_equal(c(out$leg2_pens_a, out$leg2_pens_b), c(3L, 4L))
  expect_identical(out$decided_in, "penalties")
})

test_that("finished first legs fill the scores; live and unplayed legs leave the table alone", {
  ties <- unplayed()
  part <- wwc2027_apply_results(ties, wwc2027_uefa_legs(fx("uefa_round2_leg1_partial.json")))
  filled <- !is.na(part$leg1_goals_a)
  expect_setequal(part$team_a[filled], c("Slovenia", "Finland"))
  expect_equal(part$leg1_goals_b[part$team_a == "Slovenia"], 3L)
  expect_true(is.na(part$leg1_goals_a[part$team_a == "Portugal"])) # live, not final
  expect_true(all(is.na(part$winner)))

  leg1 <- wwc2027_apply_results(ties, wwc2027_uefa_legs(fx("uefa_round2_leg1_simulated.json")))
  expect_false(anyNA(leg1$leg1_goals_a))
  expect_equal(unlist(leg1[leg1$team_a == "Portugal", c("leg1_goals_a", "leg1_goals_b")], use.names = FALSE), c(1L, 2L))
  expect_true(all(is.na(leg1$winner)))
  # Applying the same feed again changes nothing (the run's "no news" path).
  expect_identical(wwc2027_apply_results(leg1, wwc2027_uefa_legs(fx("uefa_round2_leg1_simulated.json"))), leg1)
})

test_that("finished second legs set the winners, penalties included; a thin feed never erases a result", {
  leg2 <- wwc2027_apply_results(unplayed(), wwc2027_uefa_legs(fx("uefa_round2_leg2_simulated.json")))
  expect_false(anyNA(leg2$winner))
  expect_identical(leg2$winner[leg2$team_b == "Republic of Ireland"], "Republic of Ireland") # on penalties
  expect_identical(leg2$winner[leg2$team_a == "Portugal"], "Iceland")
  # Iceland 1-1 Portugal at home: 3-2 on aggregate in 90 minutes.
  ice <- leg2[leg2$team_a == "Portugal", ]
  expect_equal(c(ice$leg2_goals_a, ice$leg2_goals_b), c(1L, 1L))
  expect_identical(ice$decided_in, "regulation")
  expect_true(is.na(ice$leg2_pens_a) && is.na(ice$leg2_pens_b))
  # Ireland 1-0 Poland, 1-1 on aggregate, a goalless extra time, 4-3 on penalties.
  irl <- leg2[leg2$team_b == "Republic of Ireland", ]
  expect_equal(c(irl$leg2_goals_a, irl$leg2_goals_b), c(0L, 1L))
  expect_equal(c(irl$leg2_pens_a, irl$leg2_pens_b), c(3L, 4L))
  expect_identical(irl$decided_in, "penalties")
  expect_identical(sort(unique(leg2$decided_in)), c("penalties", "regulation"))
  # The feed going back to "upcoming" (or empty) keeps what was recorded.
  expect_identical(wwc2027_apply_results(leg2, wwc2027_uefa_legs(fx("uefa_round2_upcoming.json"))), leg2)
  expect_identical(wwc2027_apply_results(leg2, wwc2027_uefa_legs(list())), leg2)
})

# A two-leg feed for one tie, A (home first) v B, in the feed's shape.
mini_feed <- function(leg1 = c(1L, 0L), reg2 = c(1L, 0L), tot2 = reg2, pens2 = NULL,
                      winner = "B", reason = "WIN_ON_AGGREGATE") {
  match <- function(home, away, leg, reg, tot, pens = NULL, win = NULL) {
    score <- list(regular = list(home = reg[1], away = reg[2]), total = list(home = tot[1], away = tot[2]))
    if (!is.null(pens)) score$penalty <- list(home = pens[1], away = pens[2])
    m <- list(
      round = list(metaData = list(name = "WEQ Play-offs Round 2")),
      homeTeam = list(internationalName = home), awayTeam = list(internationalName = away),
      leg = list(number = leg), status = "FINISHED",
      kickOffTime = list(dateTime = sprintf("2026-12-0%dT17:00:00Z", if (leg == 1L) 1L else 5L)),
      score = score
    )
    if (!is.null(win)) m$winner <- list(aggregate = list(reason = reason, team = list(internationalName = win)))
    m
  }
  list(
    match("A", "B", 1L, leg1, leg1),
    match("B", "A", 2L, reg2, tot2, pens2, winner)
  )
}
mini_ties <- function() data.frame(team_a = "A", team_b = "B", stringsAsFactors = FALSE)

test_that("a second leg won in extra time is told apart from 90 minutes and penalties", {
  # A won the first leg 1-0; B won the second 1-0 after 90 (1-1 on aggregate)
  # and 2-0 after extra time.
  out <- wwc2027_apply_results(mini_ties(), wwc2027_uefa_legs(mini_feed(tot2 = c(2L, 0L))))
  expect_identical(out$winner, "B")
  expect_equal(c(out$leg2_goals_a, out$leg2_goals_b), c(0L, 2L))
  expect_identical(out$decided_in, "extra_time")
  expect_true(is.na(out$leg2_pens_a))
  expect_identical(c(out$leg1_date, out$leg2_date), c("2026-12-01", "2026-12-05"))
  # The same tie settled in 90 minutes: B 2-0 at home.
  reg <- wwc2027_apply_results(mini_ties(), wwc2027_uefa_legs(mini_feed(reg2 = c(2L, 0L))))
  expect_identical(reg$decided_in, "regulation")
  # Goalless extra time, then penalties.
  pen <- wwc2027_apply_results(mini_ties(), wwc2027_uefa_legs(
    mini_feed(pens2 = c(5L, 4L), reason = "WIN_ON_PENALTIES")
  ))
  expect_identical(pen$decided_in, "penalties")
  expect_equal(c(pen$leg2_pens_a, pen$leg2_pens_b), c(4L, 5L))
})

test_that("scores that contradict the winner, or are missing, record the winner only", {
  winner_only <- function(out, winner) {
    expect_identical(out$winner, winner)
    expect_true(all(is.na(c(out$leg2_goals_a, out$leg2_goals_b, out$leg2_pens_a, out$leg2_pens_b))))
    expect_true(is.na(out$decided_in))
  }
  apply <- function(...) wwc2027_apply_results(mini_ties(), wwc2027_uefa_legs(mini_feed(...)))
  # B 2-0 at home gives B the tie, not A.
  expect_warning(out <- apply(reg2 = c(2L, 0L), winner = "A"), "do not give")
  winner_only(out, "A")
  # Level on aggregate with no shoot-out cannot have a winner.
  expect_warning(out <- apply(), "do not give")
  winner_only(out, "B")
  # Won on penalties, per the feed, but no shoot-out score.
  expect_warning(out <- apply(reason = "WIN_ON_PENALTIES"), "no shoot-out score")
  winner_only(out, "B")
  # The shoot-out's loser named as winner.
  expect_warning(out <- apply(pens2 = c(3L, 4L), reason = "WIN_ON_PENALTIES"), "do not give")
  winner_only(out, "B")
  # No score after extra time in the feed: never the 90-minute score instead.
  feed <- mini_feed(reg2 = c(2L, 0L))
  feed[[2]]$score$total <- NULL
  expect_warning(out <- wwc2027_apply_results(mini_ties(), wwc2027_uefa_legs(feed)), "no full score")
  winner_only(out, "B")
  expect_identical(out$leg1_goals_a, 1L) # the first leg is still recorded
})

test_that("a match that is not a tie the right way round stops the run", {
  legs <- wwc2027_uefa_legs(fx("uefa_round2_leg1_simulated.json"))
  swapped <- legs
  swapped$leg[swapped$home == "Portugal"] <- 2L
  expect_error(wwc2027_apply_results(unplayed(), swapped), "right way round")
  renamed <- legs
  renamed$away[renamed$away == "Republic of Ireland"] <- "Ireland"
  expect_error(wwc2027_apply_results(unplayed(), renamed), "right way round")
  odd <- wwc2027_uefa_legs(fx("uefa_round2_leg2_simulated.json"))
  odd$winner[odd$home == "Iceland"] <- "Spain"
  expect_error(wwc2027_apply_results(unplayed(), odd), "not in the tie")
})

test_that("the ties table round-trips byte for byte", {
  tmp <- withr::local_tempfile(fileext = ".csv")
  wwc2027_write_ties(wwc2027_read_ties(ties_path), tmp)
  expect_identical(unname(tools::md5sum(tmp)), unname(tools::md5sum(ties_path)))
})

test_that("the committed compact fit predates the legs and reproduces the committed forecast", {
  skip_if_not(file.exists(fit_path))
  saved <- readRDS(fit_path)
  ties <- wwc2027_read_ties(ties_path)
  expect_setequal(saved$fit$teams, c(ties$team_a, ties$team_b))
  expect_equal(nrow(saved$fit$draws$theta), 4000L)
  # A first-leg score reweights the draws: the fit must not have seen it.
  expect_true(saved$cutoff <= as.Date("2026-12-01"))
  expect_true(saved$last_match < as.Date("2026-12-01"))
  committed <- jsonlite::read_json(here::here("data", "publish", "world_cup", "kvenna", "playoff.json"))
  root <- withr::local_tempdir()
  out <- wwc2027_publish_from_saved(saved, ties, root = root, generated_at = committed$generated_at)
  again <- jsonlite::read_json(file.path(out, "playoff.json"))
  expect_identical(again, committed)
})

test_that("a simulated leg night publishes the reweighted forecast", {
  skip_if_not(file.exists(fit_path))
  saved <- readRDS(fit_path)
  ties <- wwc2027_apply_results(unplayed(), wwc2027_uefa_legs(fx("uefa_round2_leg1_simulated.json")))
  root <- withr::local_tempdir()
  out <- wwc2027_publish_from_saved(saved, ties, root = root, generated_at = "2026-12-01T22:00:00Z")
  pl <- jsonlite::read_json(file.path(out, "playoff.json"))
  expect_true(all(vapply(pl$ties, `[[`, "", "status") == "first_leg_played"))
  expect_lt(pl$effective_draws, 4000)
  ice <- pl$ties[[which(vapply(pl$ties, `[[`, "", "team_a") == "Portugal")]]
  expect_true(ice$legs[[1]]$played)
  expect_equal(c(ice$legs[[1]]$goals_home, ice$legs[[1]]$goals_away), c(1L, 2L))
  expect_null(ice$after_first_leg)

  ties2 <- wwc2027_apply_results(ties, wwc2027_uefa_legs(fx("uefa_round2_leg2_simulated.json")))
  out2 <- wwc2027_publish_from_saved(saved, ties2, root = root, generated_at = "2026-12-05T23:00:00Z")
  pl2 <- jsonlite::read_json(file.path(out2, "playoff.json"))
  expect_true(all(vapply(pl2$ties, `[[`, "", "status") == "decided"))
  expect_identical(sort(vapply(pl2$places, function(p) p$p_win, 1)), c(rep(0, 8), rep(1, 8)))
  # The second legs are recorded: Iceland 1-1 Portugal, 3-2 Iceland on aggregate.
  ice2 <- pl2$ties[[which(vapply(pl2$ties, `[[`, "", "team_a") == "Portugal")]]
  l2 <- ice2$legs[[2]]
  expect_true(l2$played)
  expect_identical(l2$home, "Iceland")
  expect_equal(c(l2$goals_home, l2$goals_away), c(1L, 1L))
  expect_false(l2$extra_time)
  expect_null(l2$penalties_home)
  expect_null(l2$p_home)
  expect_equal(c(ice2$aggregate_a, ice2$aggregate_b), c(2L, 3L))
  expect_identical(ice2$decided_in, "regulation")
  irl2 <- pl2$ties[[which(vapply(pl2$ties, `[[`, "", "team_b") == "Republic of Ireland")]]
  expect_identical(irl2$decided_in, "penalties")
  expect_true(irl2$legs[[2]]$extra_time)
  expect_equal(c(irl2$legs[[2]]$penalties_home, irl2$legs[[2]]$penalties_away), c(4L, 3L))
  expect_equal(c(irl2$aggregate_a, irl2$aggregate_b), c(1L, 1L))
  # Every tie now has both kick-off dates.
  expect_true(all(vapply(pl2$ties, function(t) identical(t$legs[[1]]$date, "2026-12-01"), TRUE)))
})

wf_path <- here::here(".github", "workflows", "wwc2027-playoff.yml")
wf_steps <- function() yaml::read_yaml(wf_path)$jobs$refresh$steps
wf_step <- function(name) {
  steps <- wf_steps()
  hit <- vapply(steps, function(s) identical(s$name, name), logical(1))
  expect_equal(sum(hit), 1L, info = name)
  steps[[which(hit)]]
}

test_that("the workflow polls only on the leg nights and stops after the play-off", {
  skip_if_not(file.exists(wf_path))
  wf <- yaml::read_yaml(wf_path)
  on <- wf[["on"]] %||% wf[["TRUE"]]
  crons <- vapply(on$schedule, `[[`, "", "cron")
  expect_setequal(crons, c("*/15 15-23 1,5 12 *", "30 0-12/2 2,6 12 *"))
  expect_identical(wf$jobs$refresh$env$LAST_DAY, "2026-12-07")
  expect_match(wf_step("Check the window")$run, '"$GITHUB_EVENT_NAME" == "schedule"', fixed = TRUE)
  expect_false(isTRUE(wf$concurrency$`cancel-in-progress`))
  expect_length(wf$permissions, 0L)
  expect_identical(wf$jobs$refresh$permissions, list(contents = "write"))
  # No refit: neither INLA nor CmdStan is installed.
  txt <- paste(readLines(wf_path, warn = FALSE), collapse = "\n")
  expect_false(grepl("INLA_VERSION|install_cmdstan|wwc2027_fit.R", txt))
})

test_that("only the ties table and the women's folder are committed, and a dry run never commits or dispatches", {
  skip_if_not(file.exists(wf_path))
  commit <- wf_step("Commit the forecast")
  adds <- regmatches(commit$run, gregexpr("git add[^\n]*", commit$run))[[1]]
  expect_identical(adds, "git add -- data/wc/structure/wwc2027_playoff_round2.csv data/publish/world_cup/kvenna/")
  expect_match(commit$`if`, "env.SIMULATE == 'none'", fixed = TRUE)
  expect_match(commit$`if`, "steps.publish.outputs.changed == 'true'", fixed = TRUE)
  expect_match(commit$`if`, "github.ref == 'refs/heads/main'", fixed = TRUE)
  expect_match(commit$run, ".github/scripts/push-with-retry.sh", fixed = TRUE)
  wf <- yaml::read_yaml(wf_path)
  notify <- wf$jobs$notify
  expect_identical(notify$environment, "ih-refresh")
  expect_match(notify$`if`, "needs.refresh.outputs.changed == 'true'", fixed = TRUE)
  expect_match(notify$`if`, "== 'none'", fixed = TRUE)
  expect_match(notify$`if`, "refs/heads/main", fixed = TRUE)
  expect_identical(notify$steps[[1]]$env$GH_TOKEN, "${{ secrets.PLATFORM_DISPATCH_TOKEN }}")
  expect_match(notify$steps[[1]]$run, "gh workflow run pull-sports-data.yml --repo metill-is/metill-platform --ref main", fixed = TRUE)
  # Each simulated feed the dispatch offers exists.
  sims <- setdiff(unlist((wf[["on"]] %||% wf[["TRUE"]])$workflow_dispatch$inputs$simulate$options), "none")
  for (s in sims) {
    expect_true(file.exists(test_path("fixtures", "wwc2027", sprintf("uefa_round2_%s_simulated.json", s))), info = s)
  }
  lines <- readLines(wf_path, warn = FALSE)
  secrets <- unique(unlist(regmatches(lines, gregexpr("secrets\\.[A-Z_]+", lines))))
  expect_setequal(secrets, paste0("secrets.", c("GITHUB_TOKEN", "PLATFORM_DISPATCH_TOKEN")))
})
