# Automatic refresh of the 2027 Women's World Cup UEFA play-off forecast
# (round 2, legs on 1 and 5 December 2026) by .github/workflows/wwc2027-playoff.yml:
# results from UEFA's public match feed, the forecast from a compact copy of
# the pre-leg fit committed under data/wc/wwc2027/, so CI never refits. WHY
# no refit: the play-off forecast conditions on first-leg scores by
# reweighting draws whose data predate the legs (a refit that saw the leg
# would count it twice), and R-INLA's Linux build on a runner does not give
# the Mac's draws bit for bit, so a refit would also move every number.

.WWC2027_UEFA_COMPETITION <- 39L
.WWC2027_UEFA_ROUND <- "WEQ Play-offs Round 2"

#' Compact copy of a women's fit for the play-off forecast.
#'
#' Keeps only what [nt_match_rates()] reads, for the teams of the ties: the
#' draws of `theta` and `delta` for those teams, `mu`, `home_for`,
#' `home_against`, and `kappa`. Match rates from the copy are identical to
#' those from the full fit, so a forecast from it is too.
#'
#' @param saved The list saved by `scripts/nt/wwc2027_fit.R` (`fit`,
#'   `cutoff`, `last_match`, ...).
#' @param teams Teams to keep.
#' @return The same list with `fit` replaced by the compact fit.
#' @noRd
wwc2027_slim_fit <- function(saved, teams) {
  fit <- saved$fit
  teams <- unique(as.character(teams))
  miss <- setdiff(teams, fit$teams)
  if (length(miss) > 0L) cli::cli_abort("Team{?s} not in the fit: {.val {miss}}.")
  d <- fit$draws
  saved$fit <- list(
    draws = list(
      theta = d$theta[, teams, drop = FALSE], delta = d$delta[, teams, drop = FALSE],
      mu = d$mu, home_for = d$home_for, home_against = d$home_against
    ),
    teams = teams, kappa = fit$kappa, hyper = fit$hyper, fixed = fit$fixed,
    settings = fit$settings
  )
  saved$source <- basename(saved$source %||% NA_character_)
  saved
}

#' Read the play-off's matches from UEFA's match feed.
#'
#' @param from,to Dates bounding the kick-offs.
#' @return The feed's JSON parsed with `simplifyVector = FALSE`: a list of
#'   matches.
#' @noRd
wwc2027_fetch_uefa <- function(from = "2026-11-30", to = "2026-12-06") {
  req <- httr2::request("https://match.uefa.com/v5/matches") |>
    httr2::req_url_query(
      competitionId = .WWC2027_UEFA_COMPETITION, seasonYear = 2027L,
      fromDate = from, toDate = to, limit = 100L, order = "ASC", offset = 0L
    ) |>
    httr2::req_user_agent("sports-pipeline (+https://github.com/metill-is/sports)") |>
    httr2::req_retry(max_tries = 4L) |>
    httr2::req_timeout(60)
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
}

#' Finished play-off legs from UEFA's match feed.
#'
#' Keeps the round-2 matches only. The score of a leg is its 90-minute
#' (`regular`) score, the model's unit; a first leg has no extra time. A
#' finished leg also carries its score after extra time (`total`), the
#' shoot-out score (`penalty`, second legs only) and, on a second leg, the
#' feed's aggregate winner and its reason, which cover extra time and
#' penalties. Every leg carries its kick-off date, finished or not.
#'
#' @param matches Parsed feed ([wwc2027_fetch_uefa()]).
#' @param round The feed's round name to keep.
#' @return Tibble `home`, `away`, `leg`, `status`, `date` (`kickOffTime`'s
#'   local `date`, else the day of its UTC `dateTime`; `NA` without either),
#'   `goals_home`, `goals_away`, `total_home`, `total_away` (`NA` unless
#'   finished, and `total` also when the feed has none), `pens_home`,
#'   `pens_away` (`NA` without a shoot-out), `winner` and
#'   `reason` (`NA` unless a finished second leg names a winner).
#' @noRd
wwc2027_uefa_legs <- function(matches, round = .WWC2027_UEFA_ROUND) {
  get <- function(x, ...) {
    for (k in c(...)) {
      if (is.null(x) || !is.list(x)) {
        return(NULL)
      }
      x <- x[[k]]
    }
    x
  }
  num <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  rows <- lapply(matches, function(m) {
    if (!identical(chr(get(m, "round", "metaData", "name")), round)) {
      return(NULL)
    }
    status <- chr(m$status)
    done <- identical(status, "FINISHED")
    date <- chr(get(m, "kickOffTime", "date"))
    if (is.na(date)) date <- substr(chr(get(m, "kickOffTime", "dateTime")), 1L, 10L)
    goals_home <- if (done) num(get(m, "score", "regular", "home")) else NA_integer_
    goals_away <- if (done) num(get(m, "score", "regular", "away")) else NA_integer_
    # No fallback to the 90-minute score: after extra time it would be wrong.
    total_home <- if (done) num(get(m, "score", "total", "home")) else NA_integer_
    total_away <- if (done) num(get(m, "score", "total", "away")) else NA_integer_
    tibble::tibble(
      home = chr(get(m, "homeTeam", "internationalName")),
      away = chr(get(m, "awayTeam", "internationalName")),
      leg = num(get(m, "leg", "number")),
      status = status,
      date = date,
      goals_home = goals_home,
      goals_away = goals_away,
      total_home = total_home,
      total_away = total_away,
      pens_home = if (done) num(get(m, "score", "penalty", "home")) else NA_integer_,
      pens_away = if (done) num(get(m, "score", "penalty", "away")) else NA_integer_,
      winner = if (done) chr(get(m, "winner", "aggregate", "team", "internationalName")) else NA_character_,
      reason = if (done) chr(get(m, "winner", "aggregate", "reason")) else NA_character_
    )
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out)) {
    out <- tibble::tibble(
      home = character(), away = character(), leg = integer(), status = character(),
      date = character(), goals_home = integer(), goals_away = integer(),
      total_home = integer(), total_away = integer(), pens_home = integer(),
      pens_away = integer(), winner = character(), reason = character()
    )
  }
  out
}

# The columns the ties table carries for results, with their types. The
# second leg's score is after extra time (`total`), the shoot-out score is
# empty without one, and `decided_in` is "regulation", "extra_time" or
# "penalties".
.WWC2027_RESULT_COLS <- list(
  leg1_date = NA_character_, leg2_date = NA_character_,
  leg1_goals_a = NA_integer_, leg1_goals_b = NA_integer_, winner = NA_character_,
  leg2_goals_a = NA_integer_, leg2_goals_b = NA_integer_,
  leg2_pens_a = NA_integer_, leg2_pens_b = NA_integer_, decided_in = NA_character_
)

# Give a ties table every result column, typed, keeping the values it has.
.wwc2027_result_cols <- function(ties) {
  for (n in names(.WWC2027_RESULT_COLS)) {
    proto <- .WWC2027_RESULT_COLS[[n]]
    x <- if (n %in% names(ties)) ties[[n]] else rep(NA, nrow(ties))
    ties[[n]] <- if (is.character(proto)) as.character(x) else as.integer(x)
  }
  ties
}

# How a finished second leg decided its tie: a shoot-out score means
# penalties; otherwise a score after extra time that differs from the
# 90-minute one means extra time (extra time is played only when the
# aggregate is level after 90 minutes, and a goalless one goes to penalties).
.wwc2027_decided_in <- function(regular_home, regular_away, total_home, total_away,
                                pens_home, pens_away) {
  if (!is.na(pens_home) && !is.na(pens_away)) {
    return("penalties")
  }
  if (!identical(c(regular_home, regular_away), c(total_home, total_away))) {
    return("extra_time")
  }
  "regulation"
}

#' Fill the play-off ties with finished legs.
#'
#' Every leg the feed dates sets `leg1_date` or `leg2_date`. A finished first
#' leg (`team_a` at home) sets `leg1_goals_a` and `leg1_goals_b`; a finished
#' second leg (`team_b` at home) with a winner sets `winner`, its score after
#' extra time (`leg2_goals_a`, `leg2_goals_b`), any shoot-out score
#' (`leg2_pens_a`, `leg2_pens_b`) and how the tie was decided
#' (`decided_in`: "regulation", "extra_time" or "penalties"). Missing result
#' columns are added. A value the feed does not have is left as it is, so an
#' empty or failed feed never erases a result. Every round-2 match in the
#' feed must belong to a tie, the right way round, or this stops: a renamed
#' team must not silently drop a result. A second leg with no score after
#' extra time, or whose scores contradict the feed's winner (by aggregate or,
#' level on aggregate, by the shoot-out), records the winner only and warns:
#' the winner is UEFA's, a misread score must not reach the page, and an
#' unattended leg night must still publish who went through.
#'
#' @param ties The ties table (`data/wc/structure/wwc2027_playoff_round2.csv`).
#' @param legs Output of [wwc2027_uefa_legs()].
#' @return `ties` with the results filled in.
#' @noRd
wwc2027_apply_results <- function(ties, legs) {
  ties <- .wwc2027_result_cols(ties)
  if (!"date" %in% names(legs)) legs$date <- NA_character_
  key1 <- paste(ties$team_a, ties$team_b, sep = "|")
  key2 <- paste(ties$team_b, ties$team_a, sep = "|")
  for (i in seq_len(nrow(legs))) {
    l <- legs[i, ]
    key <- paste(l$home, l$away, sep = "|")
    j <- if (identical(l$leg, 1L)) match(key, key1) else if (identical(l$leg, 2L)) match(key, key2) else NA_integer_
    if (is.na(j)) {
      cli::cli_abort("UEFA match {.val {l$home}} v {.val {l$away}} (leg {l$leg}) is not a tie the right way round in the ties table.")
    }
    if (!is.na(l$date)) ties[[paste0("leg", l$leg, "_date")]][j] <- l$date
    if (!identical(l$status, "FINISHED")) next
    if (l$leg == 1L) {
      if (is.na(l$goals_home) || is.na(l$goals_away)) {
        cli::cli_abort("Finished first leg {.val {l$home}} v {.val {l$away}} has no score.")
      }
      ties$leg1_goals_a[j] <- l$goals_home
      ties$leg1_goals_b[j] <- l$goals_away
    } else if (!is.na(l$winner)) {
      a <- ties$team_a[j]
      b <- ties$team_b[j]
      if (!l$winner %in% c(a, b)) {
        cli::cli_abort("Winner {.val {l$winner}} is not in the tie {.val {a}} v {.val {b}}.")
      }
      ties$winner[j] <- l$winner
      if (is.na(l$total_home) || is.na(l$total_away) || is.na(l$goals_home) || is.na(l$goals_away)) {
        cli::cli_warn("Second leg {.val {l$home}} v {.val {l$away}} has no full score: only its winner is recorded.")
        next
      }
      # The second leg has team_b at home.
      how <- .wwc2027_decided_in(
        l$goals_home, l$goals_away, l$total_home, l$total_away, l$pens_home, l$pens_away
      )
      if (identical(l$reason, "WIN_ON_PENALTIES") && how != "penalties") {
        cli::cli_warn("Second leg {.val {l$home}} v {.val {l$away}} was won on penalties but has no shoot-out score: only its winner is recorded.")
        next
      }
      if (!is.na(ties$leg1_goals_a[j])) {
        agg_a <- ties$leg1_goals_a[j] + l$total_away
        agg_b <- ties$leg1_goals_b[j] + l$total_home
        by_score <- if (how == "penalties") {
          if (agg_a != agg_b) NA_character_ else if (l$pens_away > l$pens_home) a else b
        } else if (agg_a > agg_b) a else if (agg_b > agg_a) b else NA_character_
        if (!identical(by_score, l$winner)) {
          cli::cli_warn(c(
            "The scores of {.val {a}} v {.val {b}} do not give the feed's winner {.val {l$winner}}: only the winner is recorded.",
            i = "Aggregate {agg_a}-{agg_b}, decided in {how}."
          ))
          next
        }
      }
      ties$leg2_goals_a[j] <- l$total_away
      ties$leg2_goals_b[j] <- l$total_home
      ties$leg2_pens_a[j] <- l$pens_away
      ties$leg2_pens_b[j] <- l$pens_home
      ties$decided_in[j] <- how
    }
  }
  ties
}

#' Read the play-off ties table.
#' @noRd
wwc2027_read_ties <- function(path) {
  ties <- utils::read.csv(path,
    stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = c("", "NA")
  )
  .wwc2027_result_cols(ties)
}

#' Write the play-off ties table in its committed format (no quotes, empty
#' for missing, LF line ends).
#' @noRd
wwc2027_write_ties <- function(ties, path) {
  utils::write.csv(ties, path, row.names = FALSE, na = "", quote = FALSE, fileEncoding = "UTF-8")
}

#' Publish the play-off forecast from a saved fit and the ties table.
#'
#' The one code path of both `scripts/nt/wwc2027_publish_playoff.R` (by
#' hand) and `scripts/nt/wwc2027_auto_playoff.R` (CI), so the two write the
#' same files for the same fit and ties.
#'
#' @param saved The list saved by `scripts/nt/wwc2027_fit.R`, or its compact
#'   copy ([wwc2027_slim_fit()]).
#' @param ties The ties table.
#' @param root Data root.
#' @param generated_at Passed to [publish_wwc2027_playoff()].
#' @return Invisibly the output directory.
#' @noRd
wwc2027_publish_from_saved <- function(saved, ties, root = here::here("data"), generated_at = NULL) {
  fc <- nt_two_leg_forecast(saved$fit, ties)
  publish_wwc2027_playoff(fc,
    n_direct = 7L, state_as_of = saved$cutoff, data_through = saved$last_match,
    root = root, generated_at = generated_at
  )
}
