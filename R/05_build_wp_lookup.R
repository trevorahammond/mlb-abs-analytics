# Fill the coverage required for eligible AIS. Rerun to resume partial requests.
library(tidyverse)
library(httr2)
library(jsonlite)


lookup_path <- "data/database/wp_lookup.rds"
output_path <- "data/database/wp_lookup_reconstructed.rds"
audit_dir <- "data/cleaned"
dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)

dir.create("data/database",recursive=TRUE,showWarnings=FALSE)
lookup <- if (file.exists(output_path)) readRDS(output_path) else if (file.exists(lookup_path)) {
  readRDS(lookup_path)
} else {
  tibble(savant_inning=integer(), savant_half=character(), outs=integer(),
         runners=character(), balls=integer(), strikes=integer(),
         batting_run_diff=integer(), win_prob=double())
}
preview <- new.env(parent=environment())
preview$lookup_preview <- TRUE
preview$wp_lookup <- lookup
sys.source("R/06_analysis.R", envir=preview)
d <- preview$test_abs
key <- c("savant_inning", "savant_half", "outs", "runners",
         "balls", "strikes", "batting_run_diff")
group_key <- c("savant_inning", "savant_half", "outs", "runners")
stopifnot(all(c(key, "win_prob") %in% names(lookup)),
          !anyDuplicated(lookup[key]),
          !anyNA(lookup[key]))

valid_prob <- function(x) !is.na(x) & is.finite(x) & x >= 0 & x <= 1
stopifnot(is.numeric(lookup$win_prob),
          all(is.na(lookup$win_prob) | valid_prob(lookup$win_prob)))

# 1. Find missing ORIGINAL and/or CORRECTED probabilities.
# A walk or strikeout uses a new game state; don't request 4-ball or 3-strike
# counts. Terminal game outcomes already handled in 04 have a known WP
# and do not enter this missing-scenario table.
eligible_missing <- d %>%
  filter(between(batting_run_diff, -5, 5), is.na(abs_impact_score))

scenario_keys <- function(side) {
  outcome <- paste0(side, "_terminal_outcome")
  wp <- paste0(side, "_wp")
  balls_col <- if (side == "original") "balls_after_pitch" else "balls_after_challenge"
  strikes_col <- if (side == "original") "strikes_after_pitch" else "strikes_after_challenge"
  eligible_missing %>%
    filter(is.na(.data[[wp]])) %>%
    transmute(
      game_id, play_id, pitch_number, batter,
      scenario = side,
      terminal = coalesce(.data[[outcome]], "non-terminal"),
      savant_inning = as.integer(case_when(
        terminal == "strikeout" ~ strikeout_savant_inning,
        terminal == "walk" ~ walk_savant_inning,
        TRUE ~ savant_inning)),
      savant_half = case_when(
        terminal == "strikeout" ~ strikeout_savant_half,
        terminal == "walk" ~ walk_savant_half,
        TRUE ~ savant_half),
      outs = as.integer(case_when(
        terminal == "strikeout" ~ strikeout_outs,
        terminal == "walk" ~ walk_outs,
        TRUE ~ outs)),
      runners = case_when(
        terminal == "strikeout" ~ strikeout_runners,
        terminal == "walk" ~ walk_runners,
        TRUE ~ runners),
      balls = as.integer(case_when(
        terminal == "strikeout" ~ strikeout_balls,
        terminal == "walk" ~ walk_balls,
        TRUE ~ .data[[balls_col]])),
      strikes = as.integer(case_when(
        terminal == "strikeout" ~ strikeout_strikes,
        terminal == "walk" ~ walk_strikes,
        TRUE ~ .data[[strikes_col]])),
      batting_run_diff = as.integer(case_when(
        terminal == "strikeout" ~ strikeout_run_diff,
        terminal == "walk" ~ walk_run_diff,
        TRUE ~ batting_run_diff))
    )
}

# Important: transmute evaluates new columns sequentially. The unprefixed
# keys above are used only in the corresponding assignment, and each
# alternate scenario uses the already-computed prefixed columns from 04.
needed <- bind_rows(scenario_keys("original"), scenario_keys("corrected"))
stopifnot(!anyNA(needed[key]),
          all(needed$savant_inning %in% 1:10),
          all(needed$savant_half %in% c("Top", "Bottom")),
          all(needed$outs %in% 0:2),
          all(needed$balls %in% 0:3),
          all(needed$strikes %in% 0:2),
          all(needed$runners %in% c("Empty", "1B only", "2B only", "3B only",
                                    "1B & 2B", "1B & 3B", "2B & 3B", "Loaded")))

classify <- function(cases, table) {
  cases %>%
    left_join(table %>% select(all_of(key), win_prob) %>%
                mutate(key_present = TRUE), by = key) %>%
    mutate(status = case_when(
      !between(batting_run_diff, -5, 5) ~ "Post-call score outside lookup range",
      is.na(key_present) ~ "Missing lookup key",
      !valid_prob(win_prob) ~ "Missing lookup probability",
      TRUE ~ "Probability available"
    ))
}

before <- classify(needed, lookup)
write_csv(before, file.path(audit_dir, "wp_missing_scenarios_before.csv"))
cat("\nEligible challenges currently missing AIS:", nrow(eligible_missing), "\n")
print(before %>% count(status, terminal, sort = TRUE), n = Inf)

groups <- before %>%
  filter(status %in% c("Missing lookup key", "Missing lookup probability")) %>%
  distinct(across(all_of(group_key)))

cat("\nUnique inning/half/outs/bases groups to request:", nrow(groups), "\n")
print(groups, n = Inf)

# 2. Request precisely these groups using the same endpoint and parameters
# as the original get_wp_table() in 01_download_data.R.
get_wp_table <- function(inning, half, outs, runner_1b, runner_2b, runner_3b) {
  params <- list(
    inning = inning, half = half, outs = outs,
    balls = 0, strikes = 0, situation = "", run_diff = 0,
    runners = list(`1b` = runner_1b, `2b` = runner_2b, `3b` = runner_3b),
    perspective = "bat", is_by_count = TRUE
  )
  request("https://baseballsavant.mlb.com/game-strategy-explorer") %>%
    req_url_query(type = "winexp",
                  params = jsonlite::toJSON(params, auto_unbox = TRUE)) %>%
    req_retry(max_tries = 5, backoff = ~ 2^.x) %>%
    req_timeout(30) %>%
    req_perform() %>%
    resp_body_json(simplifyVector = TRUE) %>%
    as_tibble()
}

to_lookup <- function(raw) {
  wp_cols <- grep("^bat_wins_", names(raw), value = TRUE)
  stopifnot(length(wp_cols) > 0,
            all(c("inning", "bottom_top", "outs", "bases",
                  "ball_count", "strike_count") %in% names(raw)))
  raw %>%
    select(inning, bottom_top, outs, bases, ball_count, strike_count, all_of(wp_cols)) %>%
    pivot_longer(cols = all_of(wp_cols), names_to = "run_diff_name",
                 values_to = "win_prob") %>%
    transmute(
      savant_inning = as.integer(inning),
      savant_half = as.character(bottom_top),
      outs = as.integer(outs),
      runners = as.character(bases),
      balls = as.integer(ball_count),
      strikes = as.integer(strike_count),
      batting_run_diff = case_when(
        run_diff_name == "bat_wins_0" ~ 0L,
        str_detect(run_diff_name, "minus") ~
          -as.integer(str_extract(run_diff_name, "\\d+$")),
        TRUE ~ as.integer(str_extract(run_diff_name, "\\d+$"))
      ),
      win_prob = suppressWarnings(as.numeric(win_prob))
    ) %>%
    filter(between(batting_run_diff, -5, 5),
           balls %in% 0:3, strikes %in% 0:2)
}

fetch_group <- function(i) {
  g <- groups[i, , drop = FALSE]
  message("Request ", i, "/", nrow(groups), ": ",
          g$savant_inning, " ", g$savant_half, ", ",
          g$outs, " outs, ", g$runners)
  b <- g$runners[[1]]
  tryCatch({
    Sys.sleep(0.25)
    raw <- get_wp_table(
      inning = g$savant_inning[[1]], half = g$savant_half[[1]],
      outs = g$outs[[1]],
      runner_1b = b %in% c("1B only", "1B & 2B", "1B & 3B", "Loaded"),
      runner_2b = b %in% c("2B only", "1B & 2B", "2B & 3B", "Loaded"),
      runner_3b = b %in% c("3B only", "1B & 3B", "2B & 3B", "Loaded")
    )
    tab <- to_lookup(raw) %>%
      semi_join(g, by = group_key) %>% distinct()
    if (!nrow(tab)) stop("Response did not contain the requested state")
    if (anyDuplicated(tab[key])) stop("Duplicate/conflicting lookup keys in response")
    list(data = tab, log = mutate(g, success = TRUE, rows = nrow(tab),
                                 error = NA_character_))
  }, error = function(e) {
    list(data = NULL, log = mutate(g, success = FALSE, rows = 0L,
                                  error = conditionMessage(e)))
  })
}

requests <- lapply(seq_len(nrow(groups)), fetch_group)
fetched <- bind_rows(lookup[0, c(key, "win_prob")],
                     bind_rows(lapply(requests, function(x) x$data)))
fetch_log <- bind_rows(
  mutate(groups[0, ], success = logical(), rows = integer(), error = character()),
  bind_rows(lapply(requests, function(x) x$log)))
write_csv(fetch_log, file.path(audit_dir, "wp_refresh_download_log.csv"))

# 3. Only add validated probabilities. Never overwrite a valid existing
# value or substitute zero for a missing value. Compare overlapping values
# to identify a possible change in the Savant reference table.
fetched_valid <- fetched %>%
  filter(valid_prob(win_prob), if_all(all_of(key), ~ !is.na(.x))) %>%
  distinct()
stopifnot(!anyDuplicated(fetched_valid[key]))

overlap <- lookup %>% filter(valid_prob(win_prob)) %>%
  select(all_of(key), old_wp = win_prob) %>%
  inner_join(fetched_valid, by = key) %>%
  mutate(difference = win_prob - old_wp)
conflicts <- overlap %>% filter(abs(difference) > 1e-8)
write_csv(conflicts, file.path(audit_dir, "wp_refresh_overlap_conflicts.csv"))
if (nrow(conflicts) > 0L) {
  stop("Overlapping source probabilities differ. Inspect wp_refresh_overlap_conflicts.csv; no new lookup was written.")
}

new_entries <- fetched_valid %>%
  anti_join(lookup %>% filter(valid_prob(win_prob)), by = key)
updated <- lookup %>%
  anti_join(new_entries, by = key) %>%
  bind_rows(new_entries)
stopifnot(!anyDuplicated(updated[key]))
write_csv(new_entries, file.path(audit_dir, "wp_refresh_added_values.csv"))

after <- classify(needed, updated)
write_csv(after, file.path(audit_dir, "wp_missing_scenarios_after.csv"))

remaining <- after %>% filter(status != "Probability available")
remaining_cases <- remaining %>% distinct(game_id, play_id, pitch_number)
# If an AIS is missing despite BOTH original and corrected WP being present,
# the reason is not the lookup. Report them separately; don't claim a fix.
no_missing_wp <- eligible_missing %>%
  filter(!is.na(original_wp), !is.na(corrected_wp))
summary_08 <- tibble(
  eligible_missing_ais_before = nrow(eligible_missing),
  missing_scenarios_before = nrow(before),
  groups_requested = nrow(groups),
  successful_requests = sum(fetch_log$success),
  failed_requests = sum(!fetch_log$success),
  new_probability_values = nrow(new_entries),
  scenarios_now_available = sum(after$status == "Probability available"),
  remaining_missing_scenarios = nrow(remaining),
  estimated_remaining_lookup_cases = nrow(remaining_cases),
  missing_ais_with_both_wp_present = nrow(no_missing_wp)
)
cat("\nRefresh summary:\n")
print(summary_08, width = Inf)
cat("\nRemaining scenario reasons:\n")
print(remaining %>% count(status, terminal, sort = TRUE), n = Inf)

# Save a separate candidate lookup; the original stays untouched. The AIS
# analysis must be rerun against this table to verify the actual result.
saveRDS(updated, output_path)
write_csv(summary_08, file.path(audit_dir, "wp_refresh_summary.csv"))
message("Expanded lookup saved: ", output_path)
message("Original lookup was not modified.")
if (nrow(remaining_cases) || nrow(no_missing_wp) || any(!fetch_log$success))
  message("Some cases still need review. Inspect the diagnostics before treating the refresh as complete.")

if (nrow(remaining_cases) || nrow(no_missing_wp) || any(!fetch_log$success))
  stop("Incomplete lookup. Check data/cleaned/wp_refresh_download_log.csv and retry stage 05.")
