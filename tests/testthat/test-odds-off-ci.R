# Odds left CI on 2026-12-03: no CI run needs them while betting is paused
# (owner, 2026-12-03). These tests keep it that way: no workflow runs a script
# that sends requests to Lengjan or stages odds, decisions or discovery data,
# and the scripts that would send requests refuse to run unless told to.

lengjan_request_scripts <- c(
  "02_scrape_odds.R", "0N_discover.R", "0Nc_compare_odds_sources.R"
)

test_that("no workflow runs a Lengjan script or stages odds, decision or discovery data", {
  workflow_dir <- here::here(".github", "workflows")
  skip_if_not(dir.exists(workflow_dir), "workflow dir not present")
  files <- list.files(workflow_dir, pattern = "\\.ya?ml$", full.names = TRUE)
  expect_gt(length(files), 0L)
  forbidden <- c(
    lengjan_request_scripts, "04_decide.R", "lengjan_program_once",
    "data/facts/odds", "data/decisions", "data/discovery",
    "SPORTS_ALLOW_LENGJAN_REQUESTS"
  )
  hits <- character()
  for (f in files) {
    lines <- readLines(f, warn = FALSE)
    for (token in forbidden) {
      if (any(grepl(token, lines, fixed = TRUE))) {
        hits <- c(hits, paste(basename(f), token))
      }
    }
  }
  expect_identical(hits, character())
  expect_false(file.exists(file.path(workflow_dir, "scrape-odds.yml")))
  expect_false(file.exists(file.path(workflow_dir, "discover-leagues.yml")))
})

test_that("the publish workflow is chained from fit alone", {
  yml <- readLines(here::here(".github", "workflows", "decide-publish.yml"), warn = FALSE)
  wf <- grep("^\\s*workflows:", yml, value = TRUE)
  expect_identical(trimws(wf), 'workflows: ["Fit Stan Models"]')
})

test_that("the request guard stops unless the override is set", {
  withr::local_envvar(SPORTS_ALLOW_LENGJAN_REQUESTS = NA)
  expect_error(
    stop_unless_lengjan_requests_allowed("x.R"),
    class = "sports_lengjan_requests_off"
  )
  withr::local_envvar(SPORTS_ALLOW_LENGJAN_REQUESTS = "yes")
  expect_error(
    stop_unless_lengjan_requests_allowed("x.R"),
    class = "sports_lengjan_requests_off"
  )
  withr::local_envvar(SPORTS_ALLOW_LENGJAN_REQUESTS = "1")
  expect_true(stop_unless_lengjan_requests_allowed("x.R"))
})

test_that("each Lengjan script calls the guard right after loading the package", {
  for (s in lengjan_request_scripts) {
    src <- readLines(here::here("scripts", s), warn = FALSE)
    load_at <- grep("devtools::load_all(", src, fixed = TRUE)[1]
    guard_at <- grep(sprintf('stop_unless_lengjan_requests_allowed("%s")', s), src, fixed = TRUE)
    expect_length(guard_at, 1L)
    expect_identical(guard_at, load_at + 1L, info = s)
  }
})

test_that("the team-name audit sends no live request", {
  src <- readLines(here::here("scripts", "0Nc_audit_team_names.R"), warn = FALSE)
  body <- src[!grepl("^\\s*#", src)]
  expect_false(any(grepl("lengjan_fetch_program(", body, fixed = TRUE)))
  expect_false(any(grepl('"--live"', body, fixed = TRUE)))
})

test_that("a skill names a Lengjan script only beside the override", {
  skills <- list.files(here::here(".claude", "skills"), pattern = "\\.md$", recursive = TRUE, full.names = TRUE)
  skip_if(length(skills) == 0L, "no skills")
  hits <- character()
  for (f in skills) {
    text <- readLines(f, warn = FALSE)
    names_script <- any(vapply(lengjan_request_scripts, function(s) any(grepl(s, text, fixed = TRUE)), logical(1)))
    if (names_script && !any(grepl("SPORTS_ALLOW_LENGJAN_REQUESTS", text, fixed = TRUE))) {
      hits <- c(hits, f)
    }
  }
  expect_identical(hits, character())
})

test_that("no tracked file names where odds are kept now", {
  # WHY hashes: as in test-workflow-ih-tournament.R, the words themselves must
  # not appear in this public repository. SHA-256 of each lower-case word,
  # keyed by its length; that test already covers the other private names.
  forbidden <- c(
    "17" = "51512b4a74ad602bdd38f40e58f4d3e27615be51e375605028a5604caa3342c2",
    "12" = "716ec4652275028361893bc6f5b51a0f01179138e9e951816f3f3b7999d04783"
  )
  root <- here::here()
  skip_if(Sys.which("git") == "" || !file.exists(file.path(root, ".git")), "not a git checkout")
  files <- suppressWarnings(system2("git", c("-C", shQuote(root), "-c", "core.quotePath=false", "ls-files"), stdout = TRUE))
  skip_if(length(files) == 0L, "no tracked files listed")
  text_ext <- "\\.(R|r|Rmd|qmd|md|yml|yaml|sh|py|toml|txt|csv|json|js|html|css|stan|Rproj)$"
  files <- files[grepl(text_ext, files) & !startsWith(files, "data/")]
  hits <- character()
  for (f in files) {
    path <- file.path(root, f)
    if (!file.exists(path)) next
    text <- iconv(readLines(path, warn = FALSE), "UTF-8", "UTF-8", sub = "")
    words <- unique(unlist(strsplit(tolower(text), "[^a-z0-9_-]+")))
    words <- words[nchar(words) %in% as.integer(names(forbidden))]
    if (!length(words)) next
    h <- vapply(words, digest::digest, character(1), algo = "sha256", serialize = FALSE)
    if (any(h %in% forbidden)) hits <- c(hits, f)
  }
  expect_identical(hits, character(), info = paste("names a forbidden word:", paste(hits, collapse = ", ")))
})
