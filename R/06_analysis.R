library(tidyverse)

abs_table_raw <- readRDS("data/cleaned/abs_table_raw_reconstructed.rds")
# The lookup builder uses this same calculation with an empty or partial
# reference table to identify required count, walk and strikeout states.
if (!exists("lookup_preview", inherits=FALSE)) lookup_preview <- FALSE
if (!lookup_preview) wp_lookup <- readRDS("data/database/wp_lookup_reconstructed.rds")

get_base_state_after_walk <- function(first, second, third) {

  first_occupied <- !is.na(first)
  second_occupied <- !is.na(second)
  third_occupied <- !is.na(third)

  # Bases loaded
  if (first_occupied && second_occupied && third_occupied) {
    return("Loaded")
  }

  # Runners on 1B and 2B
  if (first_occupied && second_occupied && !third_occupied) {
    return("Loaded")
  }

  # Runners on 1B and 3B
  if (first_occupied && !second_occupied && third_occupied) {
    return("Loaded")
  }

  # Runners on 2B and 3B
  if (!first_occupied && second_occupied && third_occupied) {
    return("Loaded")
  }

  # Runner on 1B
  if (first_occupied && !second_occupied && !third_occupied) {
    return("1B & 2B")
  }

  # Runner on 2B
  if (!first_occupied && second_occupied && !third_occupied) {
    return("1B & 2B")
  }

  # Runner on 3B
  if (!first_occupied && !second_occupied && third_occupied) {
    return("1B & 3B")
  }

  # Bases empty
  return("1B only")
}

run_expectancy <- tribble(
  ~runners,   ~count, ~outs_0, ~outs_1, ~outs_2,

  # 0-0
  "Empty",    "0-0", 0.494, 0.261, 0.100,
  "1B only",  "0-0", 0.890, 0.525, 0.226,
  "2B only",  "0-0", 1.133, 0.663, 0.321,
  "1B & 2B",  "0-0", 1.526, 0.935, 0.449,
  "3B only",  "0-0", 1.327, 0.932, 0.345,
  "1B & 3B",  "0-0", 1.837, 1.176, 0.479,
  "2B & 3B",  "0-0", 1.964, 1.400, 0.633,
  "Loaded",   "0-0", 2.434, 1.632, 0.762,

  # 1-0
  "Empty",    "1-0", 0.528, 0.288, 0.113,
  "1B only",  "1-0", 0.943, 0.569, 0.259,
  "2B only",  "1-0", 1.180, 0.699, 0.338,
  "1B & 2B",  "1-0", 1.619, 1.011, 0.496,
  "3B only",  "1-0", 1.317, 0.948, 0.386,
  "1B & 3B",  "1-0", 1.891, 1.219, 0.466,
  "2B & 3B",  "1-0", 1.990, 1.475, 0.636,
  "Loaded",   "1-0", 2.490, 1.744, 0.885,

  # 2-0
  "Empty",    "2-0", 0.599, 0.337, 0.139,
  "1B only",  "2-0", 1.033, 0.661, 0.299,
  "2B only",  "2-0", 1.261, 0.753, 0.377,
  "1B & 2B",  "2-0", 1.767, 1.155, 0.530,
  "3B only",  "2-0", 1.397, 1.014, 0.402,
  "1B & 3B",  "2-0", 2.001, 1.270, 0.482,
  "2B & 3B",  "2-0", 2.107, 1.535, 0.645,
  "Loaded",   "2-0", 2.569, 1.857, 1.008,

  # 3-0
  "Empty",    "3-0", 0.737, 0.420, 0.184,
  "1B only",  "3-0", 1.242, 0.769, 0.348,
  "2B only",  "3-0", 1.413, 0.858, 0.395,
  "1B & 2B",  "3-0", 2.062, 1.370, 0.690,
  "3B only",  "3-0", 1.437, 1.132, 0.457,
  "1B & 3B",  "3-0", 2.149, 1.433, 0.612,
  "2B & 3B",  "3-0", 2.360, 1.509, 0.735,
  "Loaded",   "3-0", 2.958, 2.418, 1.113,

  # 0-1
  "Empty",    "0-1", 0.461, 0.235, 0.084,
  "1B only",  "0-1", 0.831, 0.475, 0.189,
  "2B only",  "0-1", 1.072, 0.614, 0.283,
  "1B & 2B",  "0-1", 1.417, 0.856, 0.368,
  "3B only",  "0-1", 1.250, 0.898, 0.282,
  "1B & 3B",  "0-1", 1.717, 1.104, 0.439,
  "2B & 3B",  "0-1", 1.882, 1.304, 0.551,
  "Loaded",   "0-1", 2.314, 1.482, 0.640,

  # 1-1
  "Empty",    "1-1", 0.487, 0.254, 0.094,
  "1B only",  "1-1", 0.877, 0.492, 0.212,
  "2B only",  "1-1", 1.116, 0.646, 0.299,
  "1B & 2B",  "1-1", 1.466, 0.907, 0.408,
  "3B only",  "1-1", 1.275, 0.897, 0.336,
  "1B & 3B",  "1-1", 1.789, 1.117, 0.439,
  "2B & 3B",  "1-1", 1.890, 1.324, 0.547,
  "Loaded",   "1-1", 2.393, 1.562, 0.702,

  # 2-1
  "Empty",    "2-1", 0.539, 0.293, 0.116,
  "1B only",  "2-1", 0.944, 0.575, 0.261,
  "2B only",  "2-1", 1.174, 0.668, 0.320,
  "1B & 2B",  "2-1", 1.597, 0.982, 0.444,
  "3B only",  "2-1", 1.415, 0.941, 0.359,
  "1B & 3B",  "2-1", 1.871, 1.145, 0.489,
  "2B & 3B",  "2-1", 1.945, 1.338, 0.581,
  "Loaded",   "2-1", 2.473, 1.783, 0.924,

  # 3-1
  "Empty",    "3-1", 0.664, 0.371, 0.159,
  "1B only",  "3-1", 1.112, 0.708, 0.324,
  "2B only",  "3-1", 1.327, 0.767, 0.375,
  "1B & 2B",  "3-1", 1.925, 1.191, 0.633,
  "3B only",  "3-1", 1.456, 0.999, 0.429,
  "1B & 3B",  "3-1", 2.100, 1.288, 0.579,
  "2B & 3B",  "3-1", 2.200, 1.516, 0.673,
  "Loaded",   "3-1", 2.770, 2.021, 1.102,

  # 0-2
  "Empty",    "0-2", 0.409, 0.202, 0.061,
  "1B only",  "0-2", 0.755, 0.431, 0.145,
  "2B only",  "0-2", 0.979, 0.547, 0.203,
  "1B & 2B",  "0-2", 1.335, 0.751, 0.274,
  "3B only",  "0-2", 1.199, 0.775, 0.202,
  "1B & 3B",  "0-2", 1.624, 0.975, 0.345,
  "2B & 3B",  "0-2", 1.781, 1.156, 0.464,
  "Loaded",   "0-2", 2.190, 1.340, 0.555,

  # 1-2
  "Empty",    "1-2", 0.428, 0.211, 0.069,
  "1B only",  "1-2", 0.776, 0.436, 0.152,
  "2B only",  "1-2", 0.994, 0.572, 0.238,
  "1B & 2B",  "1-2", 1.359, 0.808, 0.306,
  "3B only",  "1-2", 1.204, 0.788, 0.235,
  "1B & 3B",  "1-2", 1.652, 1.049, 0.351,
  "2B & 3B",  "1-2", 1.810, 1.175, 0.414,
  "Loaded",   "1-2", 2.221, 1.375, 0.585,

  # 2-2
  "Empty",    "2-2", 0.467, 0.243, 0.086,
  "1B only",  "2-2", 0.829, 0.485, 0.183,
  "2B only",  "2-2", 1.053, 0.605, 0.246,
  "1B & 2B",  "2-2", 1.478, 0.883, 0.321,
  "3B only",  "2-2", 1.317, 0.822, 0.234,
  "1B & 3B",  "2-2", 1.692, 1.074, 0.414,
  "2B & 3B",  "2-2", 1.866, 1.225, 0.452,
  "Loaded",   "2-2", 2.220, 1.499, 0.720,

  # 3-2
  "Empty",    "3-2", 0.570, 0.310, 0.126,
  "1B only",  "3-2", 0.994, 0.603, 0.248,
  "2B only",  "3-2", 1.195, 0.684, 0.307,
  "1B & 2B",  "3-2", 1.676, 1.061, 0.451,
  "3B only",  "3-2", 1.352, 0.948, 0.321,
  "1B & 3B",  "3-2", 1.814, 1.170, 0.500,
  "2B & 3B",  "3-2", 1.996, 1.386, 0.523,
  "Loaded",   "3-2", 2.523, 1.710, 0.892
)


run_expectancy <- run_expectancy %>%
  pivot_longer(
    cols = starts_with("outs_"),
    names_to = "outs",
    values_to = "run_expectancy"
  ) %>%
  mutate(
    outs = as.integer(str_remove(outs, "outs_"))
  )

#Changing runners to match Savant run expectancy file

test_abs <- abs_table_raw %>%
  mutate(
    runners = case_when(
      is.na(runner_on_first) &
        is.na(runner_on_second) &
        is.na(runner_on_third) ~ "Empty",

      !is.na(runner_on_first) &
        is.na(runner_on_second) &
        is.na(runner_on_third) ~ "1B only",

      is.na(runner_on_first) &
        !is.na(runner_on_second) &
        is.na(runner_on_third) ~ "2B only",

      is.na(runner_on_first) &
        is.na(runner_on_second) &
        !is.na(runner_on_third) ~ "3B only",

      !is.na(runner_on_first) &
        !is.na(runner_on_second) &
        is.na(runner_on_third) ~ "1B & 2B",

      !is.na(runner_on_first) &
        is.na(runner_on_second) &
        !is.na(runner_on_third) ~ "1B & 3B",

      is.na(runner_on_first) &
        !is.na(runner_on_second) &
        !is.na(runner_on_third) ~ "2B & 3B",

      !is.na(runner_on_first) &
        !is.na(runner_on_second) &
        !is.na(runner_on_third) ~ "Loaded"
    )
  )

test_abs <- test_abs %>%
  mutate(

    original_count = paste0(balls_after_pitch, "-", strikes_after_pitch),
    corrected_count = paste0(balls_after_challenge, "-", strikes_after_challenge)

  )

#Add run_expectancy for both counts
test_abs <- test_abs %>%
  left_join(
    run_expectancy %>%
      rename(
        original_count = count,
        original_re_lookup = run_expectancy
      ),
    by = c(
      "runners",
      "original_count",
      "outs"
    )
  )

test_abs <- test_abs %>%
  left_join(
    run_expectancy %>%
      rename(
        corrected_count = count,
        corrected_re_lookup = run_expectancy
      ),
    by = c(
      "runners",
      "corrected_count",
      "outs"
    )
  )

#Code to account for terminal outcomes such as walks and strikeouts
test_abs <- test_abs %>%
  mutate(
    terminal_outcome = case_when(
      play_result %in% c("Walk", "Intent Walk") ~ "walk",

      play_result %in% c(
        "Strikeout",
        "Strikeout Double Play"
      ) ~ "strikeout",

      TRUE ~ NA_character_
    )
  )

# ------------------------------------------------------------
# IDENTIFY TERMINAL OUTCOMES FOR ORIGINAL AND CORRECTED CALL
# ------------------------------------------------------------

test_abs <- test_abs %>%
  mutate(
    original_terminal_outcome = case_when(
      strikes_after_pitch == 3 ~ "strikeout",
      balls_after_pitch == 4 ~ "walk",
      TRUE ~ NA_character_
    ),

    corrected_terminal_outcome = case_when(
      strikes_after_challenge == 3 ~ "strikeout",
      balls_after_challenge == 4 ~ "walk",
      TRUE ~ NA_character_
    )
  )

#accounts for RE without count
base_out_re <- run_expectancy %>%
  filter(count == "0-0") %>%
  select(runners, outs, base_out_re = run_expectancy)

test_abs <- test_abs %>%
  mutate(
    outs_after_strikeout = outs + 1
  ) %>%
  left_join(
    base_out_re %>%
      rename(
        outs_after_strikeout = outs,
        strikeout_re = base_out_re
      ),
    by = c(
      "runners",
      "outs_after_strikeout"
    )
  )

#Accounts for the NA values when strikeout results in final out
test_abs <- test_abs %>%
  mutate(
    strikeout_re = case_when(
      outs_after_strikeout == 3 ~ 0,
      TRUE ~ strikeout_re
    )
  )
# ============================================================
# 9. POST-WALK BASE STATE
# ============================================================

test_abs <- test_abs %>%
  mutate(

    walk_base_state = pmap_chr(
      list(
        runner_on_first,
        runner_on_second,
        runner_on_third
      ),
      get_base_state_after_walk
    )
  )


# ============================================================
# 10. RUNS SCORED ON WALK
# ============================================================

# Only a bases-loaded walk scores a run.

test_abs <- test_abs %>%
  mutate(
    walk_runs_scored = case_when(

      runners == "Loaded" ~ 1,

      TRUE ~ 0
    )
  )

# ============================================================
# 11. RE AFTER A WALK
# ============================================================

test_abs <- test_abs %>%
  left_join(
    base_out_re %>%
      rename(
        walk_base_state = runners,
        walk_re_base = base_out_re
      ),
    by = c(
      "walk_base_state",
      "outs"
    )
  ) %>%
  mutate(
    walk_re = walk_re_base + walk_runs_scored
  )


# ============================================================
# 12. FINAL ORIGINAL RE
# ============================================================

test_abs <- test_abs %>%
  mutate(
    original_re = case_when(

      # Normal non-terminal situation
      !is.na(original_re_lookup) ~ original_re_lookup,

      # Original call was a strikeout
      original_terminal_outcome == "strikeout" ~ strikeout_re,

      # Original call was a walk
      original_terminal_outcome == "walk" ~ walk_re,

      TRUE ~ NA_real_
    )
  )

# ============================================================
# 13. FINAL CORRECTED RE
# ============================================================

test_abs <- test_abs %>%
  mutate(
    corrected_re = case_when(

      # Normal non-terminal situation
      !is.na(corrected_re_lookup) ~ corrected_re_lookup,

      # Corrected call was a strikeout
      corrected_terminal_outcome == "strikeout" ~ strikeout_re,

      # Corrected call was a walk
      corrected_terminal_outcome == "walk" ~ walk_re,

      TRUE ~ NA_real_
    )
  )

# ============================================================
# 14. CLEAN UP HELPER COLUMNS
# ============================================================


test_abs <- test_abs %>%
  select(
    -original_re_lookup,
    -corrected_re_lookup,
    -outs_after_strikeout,
    -strikeout_re,
    -walk_re_base,
    -walk_re
  )

# ============================================================
# 15. Change in Count-Adjusted Run Expectancy
# ============================================================

test_abs <- test_abs %>%
  mutate(
    re_change = corrected_re - original_re
  )



# ============================================================
# 16. Base case WPA
# ============================================================

test_abs <- test_abs %>%
  mutate(
    batting_run_diff = case_when(
      half_inning == "top" ~ away_score_before - home_score_before,
      half_inning == "bottom" ~ home_score_before - away_score_before
    ),

    savant_half = case_when(
      half_inning == "top" ~ "Top",
      half_inning == "bottom" ~ "Bottom"
    ),

    savant_inning = if_else(inning >= 10, 10L, inning),

    runner_1b = !is.na(runner_on_first),
    runner_2b = !is.na(runner_on_second),
    runner_3b = !is.na(runner_on_third)
  )


test_abs <- test_abs %>%
  left_join(
    wp_lookup %>%
      rename(
        balls_after_pitch = balls,
        strikes_after_pitch = strikes,
        original_wp_lookup = win_prob
      ),
    by = c(
      "savant_inning",
      "savant_half",
      "outs",
      "runners",
      "balls_after_pitch",
      "strikes_after_pitch",
      "batting_run_diff"
    )
  )


test_abs <- test_abs %>%
  left_join(
    wp_lookup %>%
      rename(
        balls_after_challenge = balls,
        strikes_after_challenge = strikes,
        corrected_wp_lookup = win_prob
      ),
    by = c(
      "savant_inning",
      "savant_half",
      "outs",
      "runners",
      "balls_after_challenge",
      "strikes_after_challenge",
      "batting_run_diff"
    )
  )


test_abs <- test_abs %>%
  mutate(
    outs_after_strikeout = outs + 1,

    strikeout_savant_inning = case_when(
      outs == 2 & half_inning == "bottom" ~
        if_else(inning + 1 >= 10, 10L, inning + 1L),
      TRUE ~ savant_inning
    ),

    strikeout_savant_half = case_when(
      outs == 2 & half_inning == "top" ~ "Bottom",
      outs == 2 & half_inning == "bottom" ~ "Top",
      TRUE ~ savant_half
    ),

    strikeout_outs = case_when(
      outs == 2 ~ 0L,
      TRUE ~ outs + 1L
    ),

    strikeout_runners = case_when(

      # Third out leads to a new half-inning in extras
      # -> automatic runner starts on second
      outs == 2 &
        (
          (half_inning == "bottom" & inning >= 9) |
            (half_inning == "top" & inning >= 10)
        ) ~ "2B only",

      # Other third outs start with empty bases
      outs == 2 ~ "Empty",

      # Half-inning continues
      TRUE ~ runners
    ),

    strikeout_run_diff = case_when(
      outs == 2 ~ -batting_run_diff,
      TRUE ~ batting_run_diff
    ),

    strikeout_balls = 0L,
    strikeout_strikes = 0L
  )

test_abs <- test_abs %>%
  left_join(
    wp_lookup %>%
      rename(
        strikeout_savant_inning = savant_inning,
        strikeout_savant_half = savant_half,
        strikeout_outs = outs,
        strikeout_runners = runners,
        strikeout_balls = balls,
        strikeout_strikes = strikes,
        strikeout_run_diff = batting_run_diff,
        strikeout_wp_lookup = win_prob
      ),
    by = c(
      "strikeout_savant_inning",
      "strikeout_savant_half",
      "strikeout_outs",
      "strikeout_runners",
      "strikeout_balls",
      "strikeout_strikes",
      "strikeout_run_diff"
    )
  )


test_abs <- test_abs %>%
  mutate(
    strikeout_wp = case_when(

      # Strikeout does not end half inning
      outs < 2 ~ strikeout_wp_lookup,

      # Top 9+, home already ahead -> game over
      outs == 2 &
        half_inning == "top" &
        inning >= 9 &
        home_score_before > away_score_before ~ 0,

      # Other third out in top half
      outs == 2 &
        half_inning == "top" ~
        1 - strikeout_wp_lookup,

      # Bottom 9+, home trailing -> game over
      outs == 2 &
        half_inning == "bottom" &
        inning >= 9 &
        home_score_before < away_score_before ~ 0,

      # Defensive safeguard
      outs == 2 &
        half_inning == "bottom" &
        inning >= 9 &
        home_score_before > away_score_before ~ 1,

      # Other third out in bottom half
      outs == 2 &
        half_inning == "bottom" ~
        1 - strikeout_wp_lookup,

      TRUE ~ NA_real_
    )
  )


# ============================================================
# Get Walk WPA
# ============================================================

test_abs <- test_abs %>%
  mutate(
    walk_run_diff = batting_run_diff + walk_runs_scored,
    walk_savant_inning = savant_inning,
    walk_savant_half = case_when(
      half_inning == "top" ~ "Top",
      half_inning == "bottom" ~ "Bottom"
    ),
    walk_outs = outs,
    walk_runners = walk_base_state,
    walk_balls = 0L,
    walk_strikes = 0L
  )

test_abs <- test_abs %>%
  left_join(
    wp_lookup %>%
      rename(
        walk_savant_inning = savant_inning,
        walk_savant_half = savant_half,
        walk_outs = outs,
        walk_runners = runners,
        walk_balls = balls,
        walk_strikes = strikes,
        walk_run_diff = batting_run_diff,
        walk_wp_lookup = win_prob
      ),
    by = c(
      "walk_savant_inning",
      "walk_savant_half",
      "walk_outs",
      "walk_runners",
      "walk_balls",
      "walk_strikes",
      "walk_run_diff"
    )
  )


test_abs <- test_abs %>%
  mutate(
    walk_wp = case_when(

      # Walk is not relevant for this challenge
      !(original_terminal_outcome %in% "walk") &
        !(corrected_terminal_outcome %in% "walk") ~ NA_real_,

      # Bottom 9+ and the walk gives the home team the lead:
      # game is over, batting team's WP = 1
      inning >= 9 &
        half_inning == "bottom" &
        walk_run_diff > 0 ~ 1,

      # Otherwise the game continues and Savant lookup is
      # already from the same batting team's perspective
      TRUE ~ walk_wp_lookup
    )
  )


# ============================================================
# Final WPA (NA when required WP estimates are unavailable)
# ============================================================

test_abs <- test_abs %>%
  mutate(
    original_wp = case_when(
      original_terminal_outcome == "strikeout" ~ strikeout_wp,
      original_terminal_outcome == "walk" ~ walk_wp,
      TRUE ~ original_wp_lookup
    ),
    corrected_wp = case_when(
      corrected_terminal_outcome == "strikeout" ~ strikeout_wp,
      corrected_terminal_outcome == "walk" ~ walk_wp,
      TRUE ~ corrected_wp_lookup
    )

  )

test_abs <- test_abs %>%
  mutate(
    abs_wpa_change = case_when(

      # Upheld challenge = game state did not change
      overturned == FALSE ~ 0,

      # Overturned and both WPs available
      !is.na(original_wp) &
        !is.na(corrected_wp) ~
        abs(corrected_wp - original_wp),

      # Overturned but Savant doesn't provide the required WP
      TRUE ~ NA_real_
    )
  )

# ============================================================
# 17. CHALLENGING TEAM IMPACT
# ============================================================

test_abs <- test_abs %>%
  mutate(
    batting_team = case_when(
      half_inning == "top" ~ away_team,
      half_inning == "bottom" ~ home_team
    ),

    fielding_team = case_when(
      half_inning == "top" ~ home_team,
      half_inning == "bottom" ~ away_team
    ),

    challenge_side = case_when(
      challenging_team == batting_team ~ "Offense",
      challenging_team == fielding_team ~ "Defense",
      TRUE ~ NA_character_
    ),

    signed_wp_change = corrected_wp - original_wp,

    challenge_re_value = case_when(
      overturned == FALSE ~ 0,
      challenge_side == "Offense" ~ re_change,
      challenge_side == "Defense" ~ -re_change,
      TRUE ~ NA_real_
    ),

    challenge_wp_value = case_when(
      overturned == FALSE ~ 0,
      challenge_side == "Offense" ~ signed_wp_change,
      challenge_side == "Defense" ~ -signed_wp_change,
      TRUE ~ NA_real_
    )
  )

# ============================================================
# 18. ABS IMPACT SCORE
# ============================================================

test_abs <- test_abs %>%
  mutate(
    abs_impact_score = challenge_wp_value * 100
  )

# ============================================================
# 19. VALIDATE FINAL ANALYSIS TABLE
# ============================================================

stopifnot(
  nrow(test_abs) == nrow(abs_table_raw),
  !anyNA(test_abs$challenge_side),
  !anyNA(test_abs$challenge_re_value),
  all(between(test_abs$original_wp, 0, 1), na.rm = TRUE),
  all(between(test_abs$corrected_wp, 0, 1), na.rm = TRUE),
  all(
    test_abs$abs_impact_score[
      test_abs$overturned == FALSE
    ] == 0
  )
)

# ============================================================

if (!lookup_preview) {
  stopifnot(!any(is.na(test_abs$abs_impact_score) & abs(test_abs$batting_run_diff)<=5))
  saveRDS(test_abs, "data/database/test_abs.rds")
}
