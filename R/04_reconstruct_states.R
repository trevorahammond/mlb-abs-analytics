# Reconstruct pre-pitch states from cached MLB feeds.
raw_path <- "data/raw/abs_table_raw.rds"
cache_dir <- "data/raw/game_feeds"
audit_dir <- "data/cleaned"
corrected_path <- "data/cleaned/abs_table_raw_reconstructed.rds"

# ---- 1. Helpers ------------------------------------------------------------
scalar <- function(x, default = NA) {
  if (length(x) != 1L || is.list(x) || is.na(x)) default else x
}
chr <- function(x) as.character(scalar(x, NA_character_))
num <- function(x) suppressWarnings(as.integer(scalar(x, NA_integer_)))
require_ok <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}
base_names <- c("1B", "2B", "3B")
empty_bases <- function() setNames(rep(NA_character_, 3L), base_names)
base_label <- function(bases) {
  occupied <- !is.na(bases) & nzchar(bases)
  if (!any(occupied)) return("Empty")
  if (all(occupied)) return("Loaded")
  if (sum(occupied) == 1L) return(paste(base_names[occupied], "only"))
  paste(base_names[occupied], collapse = " & ")
}
# Names match the columns in the original ABS table. IDs are used internally
# to check that a movement belongs to the runner actually occupying a base.
person <- function(p) {
  list(id = chr(p$id), name = chr(p$fullName))
}
# Action records often supply an ID and link only. Resolve the full name
# from the game-specific player directory, without parsing descriptions.
person_from_directory <- function(p, players) {
  result <- person(p)
  if (is.na(result$name) && !is.na(result$id)) {
    hit <- players[[paste0("ID", result$id)]]
    if (is.null(hit)) {
      matches <- Filter(function(x) isTRUE(chr(x$id) == result$id), players)
      if (length(matches) == 1L) hit <- matches[[1L]]
    }
    if (!is.null(hit) && isTRUE(chr(hit$id) == result$id))
      result$name <- chr(hit$fullName)
  }
  result
}
same_person <- function(id1, name1, id2, name2) {
  if (!is.na(id1) && !is.na(id2)) return(id1 == id2)
  !is.na(name1) && !is.na(name2) && name1 == name2
}
event_type <- function(e) {
  tolower(chr(e$details$eventType))
}
same_half <- function(a, b) {
  identical(num(a$about$inning), num(b$about$inning)) &&
    identical(chr(a$about$halfInning), chr(b$about$halfInning))
}

# Build an index ONCE per game, rather than scanning its feed for every row.
index_game <- function(feed, game_id) {
  feed_id <- num(feed$gameData$game$pk)
  if (is.na(feed_id)) feed_id <- num(feed$gamePk)
  if (!is.na(feed_id)) require_ok(feed_id == game_id, "Wrong game in cache")
  plays <- feed$liveData$plays$allPlays
  require_ok(length(plays) > 0L, "Game feed has no plate appearances")
  entries <- lapply(seq_along(plays), function(i) {
    events <- plays[[i]]$playEvents
    if (!length(events)) return(NULL)
    data.frame(
      play_id = vapply(events, function(e) chr(e$playId), character(1)),
      play_pos = i,
      event_pos = seq_along(events),
      stringsAsFactors = FALSE
    )
  })
  idx <- do.call(rbind, entries)
  require_ok(!is.null(idx), "No events in game")
  idx <- idx[!is.na(idx$play_id) & nzchar(idx$play_id), , drop = FALSE]
  list(plays = plays, index = idx, players = feed$gameData$players)
}

# Only movements with a recorded event index BEFORE the challenged pitch
# may alter its state. Terminal walk/strikeout movements must not be applied.
read_movements <- function(play) {
  if (!length(play$runners)) {
    return(data.frame(index = integer(), type = character(),
                      id = character(), name = character(),
                      start = character(), end = character(),
                      out = logical(), out_number = integer(),
                      scored = logical(), stringsAsFactors = FALSE))
  }
  do.call(rbind, lapply(play$runners, function(r) {
    end <- chr(r$movement$end)
    data.frame(
      index = num(r$details$playIndex),
      type = chr(r$details$eventType),
      id = chr(r$details$runner$id),
      name = chr(r$details$runner$fullName),
      start = chr(r$movement$start),
      end = end,
      out = isTRUE(r$movement$isOut),
      out_number = num(r$movement$outNumber),
      scored = isTRUE(r$details$isScoringEvent) |
        (!isTRUE(r$movement$isOut) & !is.na(end) &
           tolower(end) %in% c("score", "home", "4b")),
      stringsAsFactors = FALSE
    )
  }))
}

# A single event index can record a steal followed by an advance on an
# error by the SAME runner (e.g. 1B -> 2B -> 3B). Collapse each verified
# continuous chain to its initial start and final destination before
# applying movements simultaneously across different runners.
collapse_movement_chains <- function(moves) {
  moves <- unique(moves)
  # Ignore pure bookkeeping in the same way as the original movement logic.
  moves <- moves[!(is.na(moves$start) & is.na(moves$end) &
                    !moves$out & !moves$scored), , drop = FALSE]
  if (nrow(moves) <= 1L) return(moves)
  keys <- ifelse(!is.na(moves$id), paste0("id:", moves$id),
                 ifelse(!is.na(moves$name), paste0("name:", moves$name),
                        paste0("unknown:", seq_len(nrow(moves)))))
  groups <- split(seq_len(nrow(moves)), factor(keys, levels = unique(keys)))
  do.call(rbind, lapply(groups, function(ix) {
    if (length(ix) == 1L) return(moves[ix, , drop = FALSE])
    chain <- moves[ix, , drop = FALSE]
    for (j in seq_len(nrow(chain) - 1L)) {
      require_ok(!chain$out[j] && !chain$scored[j] &&
                   !is.na(chain$end[j]) &&
                   chain$end[j] %in% base_names &&
                   identical(chain$end[j], chain$start[j + 1L]),
                 "Same-runner movement chain is not continuous")
    }
    combined <- chain[1L, , drop = FALSE]
    last <- chain[nrow(chain), , drop = FALSE]
    combined$end <- last$end
    combined$out <- last$out
    combined$out_number <- last$out_number
    combined$scored <- last$scored
    combined
  }))
}

# Apply all movements at one event together: clear the old positions first,
# then fill destinations. This avoids overwriting runners on force advances.
apply_moves <- function(state, moves) {
  if (!nrow(moves)) return(state)
  moves <- collapse_movement_chains(moves)
  before <- state
  used <- character()
  active <- logical(nrow(moves))

  for (i in seq_len(nrow(moves))) {
    m <- moves[i, ]
    start <- m$start
    end <- m$end
    # Non-movement bookkeeping records are harmless unless an out/score.
    if (is.na(start) && is.na(end) && !m$out && !m$scored) next
    require_ok(!is.na(m$name) || !is.na(m$id), "Movement has no runner identity")
    require_ok(is.na(start) || start %in% base_names,
               paste("Unknown starting base:", start))
    require_ok(is.na(end) || end %in% base_names ||
                 tolower(end) %in% c("score", "home", "4b"),
               paste("Unknown ending base:", end))
    require_ok(!m$out || !m$scored, "Movement both scores and records an out")
    if (!is.na(start)) {
      require_ok(!is.na(before$names[start]) || !is.na(before$ids[start]),
                 paste("Movement starts on unoccupied base:", start))
      require_ok(same_person(before$ids[start], before$names[start], m$id, m$name),
                 paste("Runner identity mismatch at", start))
      require_ok(!start %in% used, paste("Multiple movements from", start))
      used <- c(used, start)
      state$ids[start] <- NA_character_
      state$names[start] <- NA_character_
    }
    active[i] <- TRUE
  }

  for (i in which(active)) {
    m <- moves[i, ]
    if (m$out) {
      state$outs <- state$outs + 1L
    } else if (m$scored) {
      state$runs <- state$runs + 1L
    } else if (!is.na(m$end) && m$end %in% base_names) {
      require_ok(is.na(state$ids[m$end]) && is.na(state$names[m$end]),
                 paste("Two runners assigned to", m$end))
      state$ids[m$end] <- m$id
      state$names[m$end] <- m$name
    } else {
      stop("Runner disappears without an out or score", call. = FALSE)
    }
  }

  ids <- unname(state$ids[!is.na(state$ids)])
  require_ok(!anyDuplicated(ids), "Same runner occupies multiple bases")
  require_ok(state$outs <= 2L, "Half-inning ended before challenged pitch")
  state
}

# Some feeds explicitly record a runner placement or substitution as an
# action rather than a runner movement. Use it only when identity and base
# are explicit. Otherwise flag the row for inspection rather than guessing.
apply_action <- function(state, event, moves, players = list()) {
  typ <- event_type(event)
  if (is.na(typ)) typ <- ""
  desc <- tolower(chr(event$details$description))
  if (is.na(desc)) desc <- ""
  placement <- typ %in% c("runner_placement", "runner_placed") ||
    grepl("runner placement|starts? (the )?inning (on|at) second|starts? (the )?inning (on|at) 2nd", desc)
  pinch <- typ %in% c("offensive_substitution", "pinch_runner") &&
    (grepl("pinch[- ]?run", desc) || typ == "pinch_runner")
  if (!placement && !pinch) return(state)
  if (placement && nrow(moves) &&
      any(!moves$out & !is.na(moves$end) & moves$end == "2B")) return(state)

  p <- person_from_directory(event$player, players)
  if (is.na(p$id) && is.na(p$name))
    p <- person_from_directory(event$details$player, players)
  b <- num(event$base)
  if (is.na(b)) b <- num(event$details$base)
  b <- if (!is.na(b) && b %in% 1:3) base_names[b] else NA_character_
  if (placement) {
    if (is.na(b)) b <- "2B"
    require_ok(b == "2B", "Unexpected runner placement base")
    require_ok(!is.na(p$name), "Automatic runner placement lacks a name")
    require_ok(is.na(state$names[b]), "Runner placement on occupied base")
  } else {
    replaced <- person_from_directory(event$replacedPlayer, players)
    if (is.na(replaced$id) && is.na(replaced$name))
      replaced <- person_from_directory(event$details$replacedPlayer, players)
    if (is.na(b)) {
      matches <- which(vapply(base_names, function(k) {
        same_person(state$ids[k], state$names[k], replaced$id, replaced$name)
      }, logical(1)))
      if (length(matches) == 1L) b <- base_names[matches]
    }
    require_ok(!is.na(b) && !is.na(p$name) && !is.na(state$names[b]),
               "Pinch-runner substitution cannot be assigned to a base")
    if (!is.na(replaced$id) || !is.na(replaced$name)) {
      require_ok(same_person(state$ids[b], state$names[b], replaced$id, replaced$name),
                 "Pinch-runner substitution replaces unexpected runner")
    }
  }
  state$ids[b] <- p$id
  state$names[b] <- p$name
  state
}

# ---- 2. Reconstruct a single challenge -------------------------------------
# The original and cached feeds for game 823220 have different pitch IDs.
# Search only within the same game; require an exact, unique match on the
# baseball context, review metadata and corrected count. Never guess by
# pitch number alone. Keep both IDs in the audit and retain the original ID.
context_match <- function(game, row, index_row) {
  play <- game$plays[[index_row$play_pos]]
  event <- play$playEvents[[index_row$event_pos]]
  source <- chr(row$review_source)
  if (!source %in% c("event", "play")) return(FALSE)
  review <- if (source == "event") event$reviewDetails else play$reviewDetails
  if (source == "play") {
    pp <- which(vapply(play$playEvents, function(e) !is.na(num(e$pitchNumber)), logical(1)))
    if (!length(pp) || index_row$event_pos != tail(pp, 1L)) return(FALSE)
  }
  checks <- c(
    num(play$about$inning) == num(row$inning),
    chr(play$about$halfInning) == chr(row$half_inning),
    chr(play$matchup$batter$fullName) == chr(row$batter),
    chr(play$matchup$pitcher$fullName) == chr(row$pitcher),
    num(event$pitchNumber) == num(row$pitch_number),
    chr(event$details$code) == chr(row$decision_code),
    num(event$count$balls) == num(row$balls_after_challenge),
    num(event$count$strikes) == num(row$strikes_after_challenge),
    chr(review$reviewType) == "MJ",
    is.logical(review$isOverturned) && length(review$isOverturned) == 1L &&
      isTRUE(review$isOverturned == row$overturned),
    num(review$challengeTeamId) == num(row$challenge_team_id),
    chr(review$player$fullName) == chr(row$challenging_player)
  )
  isTRUE(all(checks))
}

reconstruct_challenge <- function(game, row) {
  match_rows <- which(game$index$play_id == as.character(row$play_id))
  match_method <- "exact_id"
  if (length(match_rows) != 1L) {
    # If the original ID is ambiguous, first limit to those exact ID hits.
    # If the ID is absent, test all pitch events in the same game.
    candidates <- if (length(match_rows)) match_rows else seq_len(nrow(game$index))
    match_rows <- candidates[vapply(candidates, function(j) {
      context_match(game, row, game$index[j, , drop = FALSE])
    }, logical(1))]
    require_ok(length(match_rows) == 1L,
               "Challenged pitch ID missing/duplicated and context match not unique")
    match_method <- "verified_context"
  }
  hit <- game$index[match_rows, , drop = FALSE]
  i <- hit$play_pos
  k <- hit$event_pos
  play <- game$plays[[i]]
  event <- play$playEvents[[k]]
  target_index <- num(event$index)
  require_ok(!is.na(target_index), "Challenged pitch has no event index")
  require_ok(num(event$pitchNumber) == num(row$pitch_number),
             "Pitch number does not match")
  require_ok(num(play$about$inning) == num(row$inning) &&
               chr(play$about$halfInning) == chr(row$half_inning),
             "Inning/half does not match")
  require_ok(chr(play$matchup$batter$fullName) == chr(row$batter) &&
               chr(play$matchup$pitcher$fullName) == chr(row$pitcher),
             "Batter/pitcher does not match")
  review <- if (chr(row$review_source) == "event") event$reviewDetails else play$reviewDetails
  require_ok(chr(review$reviewType) == "MJ", "Review type does not match")
  require_ok(is.logical(review$isOverturned) && length(review$isOverturned) == 1L &&
               !is.na(review$isOverturned) &&
               review$isOverturned == row$overturned, "Review outcome does not match")
  require_ok(num(review$challengeTeamId) == num(row$challenge_team_id),
             "Review team does not match")
  if (chr(row$review_source) == "play") {
    pitch_positions <- which(vapply(play$playEvents,
      function(e) !is.na(num(e$pitchNumber)), logical(1)))
    require_ok(length(pitch_positions) > 0L && k == tail(pitch_positions, 1L),
               "Play-level review not attached to last pitch")
  }

  # State at the beginning of this plate appearance.
  state <- list(ids = empty_bases(), names = empty_bases(), outs = 0L, runs = 0L)
  away_before <- home_before <- 0L
  previous <- NULL
  if (i > 1L) {
    previous <- game$plays[[i - 1L]]
    require_ok(num(previous$atBatIndex) + 1L == num(play$atBatIndex),
               "Nonconsecutive plate appearances")
    away_before <- num(previous$result$awayScore)
    home_before <- num(previous$result$homeScore)
    require_ok(!is.na(away_before) && !is.na(home_before),
               "Missing previous plate appearance score")
    if (same_half(previous, play)) {
      state$outs <- num(previous$count$outs)
      require_ok(!is.na(state$outs) && state$outs %in% 0:2,
                 "Invalid previous plate appearance outs")
      for (j in seq_along(base_names)) {
        key <- c("postOnFirst", "postOnSecond", "postOnThird")[j]
        p <- person(previous$matchup[[key]])
        state$ids[j] <- p$id
        state$names[j] <- p$name
      }
    }
  }

  moves <- read_movements(play)
  require_ok(!anyNA(moves$index), "Runner movement missing event index")
  event_indices <- vapply(play$playEvents, function(e) num(e$index), integer(1))
  require_ok(!anyNA(event_indices) && !anyDuplicated(event_indices) &&
               !is.unsorted(event_indices, strictly = TRUE),
             "Invalid event ordering")
  require_ok(all(moves$index %in% event_indices), "Runner movement refers to unknown event")
  before_positions <- which(event_indices < target_index)
  prior_moves <- moves[moves$index < target_index, , drop = FALSE]

  # Extra-inning runner starts: fail closed if the feed doesn't explicitly
  # establish the starting runner. No guess from a previous half-inning.
  new_half <- is.null(previous) || !same_half(previous, play)
  extra_start <- new_half && num(play$about$inning) >= 10L
  placement_seen <- FALSE
  for (pos in before_positions) {
    ev <- play$playEvents[[pos]]
    mm <- prior_moves[prior_moves$index == event_indices[pos], , drop = FALSE]
    placement_action <- event_type(ev) %in% c("runner_placement", "runner_placed")
    placement_move <- nrow(mm) > 0L && any(!is.na(mm$type) &
      tolower(mm$type) %in% c("runner_placement", "runner_placed"))
    state <- apply_action(state, ev, mm, game$players)
    state <- apply_moves(state, mm)
    if (placement_action || placement_move || (extra_start && pos == 1L &&
        !is.na(state$names["2B"]))) placement_seen <- TRUE
  }
  if (extra_start) require_ok(placement_seen, "Extra-inning starting runner unresolved")

  # Check the reconstructed outs/count against the most recent prior event.
  # The challenged event itself can contain an after-pitch count.
  prior_events <- play$playEvents[before_positions]
  prior_counts <- Filter(function(e) {
    !is.na(num(e$count$balls)) && !is.na(num(e$count$strikes))
  }, prior_events)
  if (length(prior_counts)) {
    last_count <- tail(prior_counts, 1L)[[1]]$count
    pre_balls <- num(last_count$balls)
    pre_strikes <- num(last_count$strikes)
  } else {
    require_ok(num(event$pitchNumber) == 1L, "No earlier count for non-first pitch")
    pre_balls <- pre_strikes <- 0L
  }
  require_ok(pre_balls %in% 0:3 && pre_strikes %in% 0:2,
             "Invalid reconstructed pre-pitch count")
  require_ok(pre_balls == num(row$balls_before_pitch) &&
               pre_strikes == num(row$strikes_before_pitch),
             "Pre-pitch count disagrees with original data")
  prior_out_events <- Filter(function(e) !is.na(num(e$count$outs)), prior_events)
  if (length(prior_out_events)) {
    prior_outs <- num(tail(prior_out_events, 1L)[[1]]$count$outs)
    require_ok(prior_outs == state$outs, "Prior event outs disagree with reconstructed outs")
  } else {
    # On a first pitch without preceding counts, a disagreement is ambiguous.
    require_ok(num(row$outs) == state$outs, "First-pitch outs disagree with previous play")
  }

  # Reconcile all scoring movements in the PA with its final score so that
  # incomplete scoring records do not silently produce an incorrect score.
  away_final <- num(play$result$awayScore)
  home_final <- num(play$result$homeScore)
  require_ok(!is.na(away_final) && !is.na(home_final), "Missing final play score")
  top <- chr(play$about$halfInning) == "top"
  batting_delta <- if (top) away_final - away_before else home_final - home_before
  fielding_delta <- if (top) home_final - home_before else away_final - away_before
  require_ok(fielding_delta == 0L && batting_delta >= 0L &&
               sum(unique(moves)$scored) == batting_delta,
             "Scoring movements do not reconcile to play score")
  require_ok(state$runs <= batting_delta, "Too many runs before pitch")
  if (top) away_before <- away_before + state$runs else
    home_before <- home_before + state$runs

  # Missing runner names must not be interpreted as empty bases by 04.
  require_ok(!any(!is.na(state$ids) & is.na(state$names)),
             "Occupied base has no runner name")
  list(
    status = "resolved", reason = NA_character_,
    feed_play_id = chr(event$playId), match_method = match_method,
    new_first = unname(state$names[1]),
    new_second = unname(state$names[2]),
    new_third = unname(state$names[3]),
    new_runners = base_label(state$names),
    new_outs = state$outs,
    new_away_score = away_before,
    new_home_score = home_before,
    new_run_diff = if (top) away_before - home_before else home_before - away_before,
    earlier_movements = nrow(prior_moves),
    prior_runs = state$runs
  )
}

unresolved <- function(reason) list(
  status = "unresolved", reason = reason,
  feed_play_id = NA_character_, match_method = NA_character_,
  new_first = NA_character_, new_second = NA_character_, new_third = NA_character_,
  new_runners = NA_character_, new_outs = NA_integer_,
  new_away_score = NA_integer_, new_home_score = NA_integer_,
  new_run_diff = NA_integer_, earlier_movements = NA_integer_,
  prior_runs = NA_integer_
)

# ---- 3. Local sanity checks ------------------------------------------------
# Synthetic tests: simultaneous force advances and a wild pitch before a
# challenged pitch. These test the movement logic without any downloads.
movement <- function(start, end, id, name, out = FALSE, scored = FALSE) {
  data.frame(index = 0L, type = "test", id = id, name = name,
             start = start, end = end, out = out, out_number = NA_integer_,
             scored = scored, stringsAsFactors = FALSE)
}
s <- list(ids = c("1B" = "1", "2B" = "2", "3B" = NA_character_),
          names = c("1B" = "A", "2B" = "B", "3B" = NA_character_),
          outs = 1L, runs = 0L)
s2 <- apply_moves(s, rbind(movement("1B", "2B", "1", "A"),
                          movement("2B", "3B", "2", "B")))
stopifnot(base_label(s2$names) == "2B & 3B",
          s2$names["2B"] == "A", s2$names["3B"] == "B")
s3 <- apply_moves(s2, movement("3B", "score", "2", "B", scored = TRUE))
stopifnot(base_label(s3$names) == "2B only", s3$runs == 1L)
s4 <- apply_moves(s3, movement("2B", NA_character_, "1", "A", out = TRUE))
stopifnot(base_label(s4$names) == "Empty", s4$outs == 2L)
# Regression test: same runner advances twice while the other
# runner scores at that same event.
chain_state <- list(ids = c("1B" = "1", "2B" = NA_character_, "3B" = "3"),
                    names = c("1B" = "A", "2B" = NA_character_, "3B" = "C"),
                    outs = 1L, runs = 0L)
chain_result <- apply_moves(chain_state, rbind(
  movement("1B", "2B", "1", "A"),
  movement("2B", "3B", "1", "A"),
  movement("3B", "score", "3", "C", scored = TRUE)))
stopifnot(base_label(chain_result$names) == "3B only",
          chain_result$names["3B"] == "A", chain_result$runs == 1L)
# Action records contain only IDs: resolve the names from the directory.
test_players <- list(ID9 = list(id = 9L, fullName = "Runner Nine"))
test_placement <- list(details = list(eventType = "runner_placed",
                      description = "Runner Nine starts inning at 2nd base."),
                      player = list(id = 9L), base = 2L)
test_state <- list(ids = empty_bases(), names = empty_bases(), outs = 0L, runs = 0L)
test_state <- apply_action(test_state, test_placement, data.frame(), test_players)
stopifnot(test_state$names["2B"] == "Runner Nine")
test_players$ID10 <- list(id = 10L, fullName = "Runner Ten")
test_pinch <- list(details = list(eventType = "offensive_substitution",
                    description = "Pinch-runner Runner Ten replaces Runner Nine."),
                    player = list(id = 10L), replacedPlayer = list(id = 9L),
                    base = 2L)
test_state <- apply_action(test_state, test_pinch, data.frame(), test_players)
stopifnot(test_state$names["2B"] == "Runner Ten", test_state$ids["2B"] == "10")
message("Movement and action sanity checks passed.")

# ---- 4. Verify the complete cache -----------------------------------------
require_ok(file.exists(raw_path), paste("Missing original raw table:", raw_path))
raw <- readRDS(raw_path)
required_columns <- c("game_id", "play_id", "pitch_number", "inning",
  "half_inning", "batter", "pitcher", "review_source", "overturned",
  "challenge_team_id", "balls_before_pitch", "strikes_before_pitch",
  "decision_code", "balls_after_challenge", "strikes_after_challenge",
  "challenging_player", "runner_on_first", "runner_on_second", "runner_on_third", "outs",
  "away_score_before", "home_score_before", "score_differential")
require_ok(all(required_columns %in% names(raw)),
           paste("Missing raw columns:", paste(setdiff(required_columns, names(raw)), collapse = ", ")))
require_ok(nrow(raw) > 0L && !anyNA(raw$game_id) && !anyNA(raw$play_id),
           "Missing challenge identifiers")
require_ok(!anyDuplicated(raw[c("game_id", "play_id", "pitch_number")]),
           "Duplicate challenge keys in raw table")

games <- sort(unique(raw$game_id))
files <- file.path(cache_dir, paste0(games, ".rds"))
missing_games <- games[!file.exists(files)]
require_ok(length(missing_games) == 0L,
  sprintf("%d of %d games are not cached yet. Finish script 06 and rerun.",
          length(missing_games), length(games)))
dir.create(audit_dir, showWarnings = FALSE, recursive = TRUE)
message(sprintf("Reconstructing %d challenges across %d cached games.", nrow(raw), length(games)))

# Preserve the previous audit for a regression check before overwriting it.
previous_audit_path <- file.path(audit_dir, "game_state_audit_before_v2.rds")
if (!file.exists(previous_audit_path))
  previous_audit_path <- file.path(audit_dir, "game_state_audit.rds")
baseline_audit <- if (file.exists(previous_audit_path)) readRDS(previous_audit_path) else NULL

# ---- 5. Process every challenge, reading each game once ---------------------
results <- vector("list", nrow(raw))
for (g in seq_along(games)) {
  game_id <- games[g]
  rows <- which(raw$game_id == game_id)
  game <- tryCatch(index_game(readRDS(files[g]), game_id),
                   error = function(e) e)
  for (r in rows) {
    state <- if (inherits(game, "error")) {
      unresolved(conditionMessage(game))
    } else {
      tryCatch(reconstruct_challenge(game, raw[r, , drop = FALSE]),
               error = function(e) unresolved(conditionMessage(e)))
    }
    results[[r]] <- as.data.frame(state, stringsAsFactors = FALSE)
  }
  if (g %% 50L == 0L || g == length(games))
    message(sprintf("Games processed: %d / %d", g, length(games)))
}

audit <- cbind(as.data.frame(raw[c("game_id", "play_id", "pitch_number",
  "inning", "half_inning", "batter", "pitcher", "overturned")]),
  old_first = as.character(raw$runner_on_first),
  old_second = as.character(raw$runner_on_second),
  old_third = as.character(raw$runner_on_third),
  old_outs = raw$outs,
  old_away_score = raw$away_score_before,
  old_home_score = raw$home_score_before,
  old_run_diff = raw$score_differential,
  do.call(rbind, results))
audit$old_runners <- vapply(seq_len(nrow(audit)), function(i) {
  base_label(c(audit$old_first[i], audit$old_second[i], audit$old_third[i]))
}, character(1))
resolved <- audit$status == "resolved"
same_value <- function(a, b) (is.na(a) & is.na(b)) |
  (!is.na(a) & !is.na(b) & a == b)
audit$bases_changed <- ifelse(resolved, audit$old_runners != audit$new_runners, NA)
audit$runner_names_changed <- ifelse(resolved,
  !(same_value(audit$old_first, audit$new_first) &
    same_value(audit$old_second, audit$new_second) &
    same_value(audit$old_third, audit$new_third)), NA)
audit$outs_changed <- ifelse(resolved, audit$old_outs != audit$new_outs, NA)
audit$score_changed <- ifelse(resolved,
  audit$old_away_score != audit$new_away_score |
    audit$old_home_score != audit$new_home_score, NA)
audit$any_change <- audit$bases_changed | audit$runner_names_changed |
  audit$outs_changed | audit$score_changed

# Ensure two original challenges did not map to the same cached pitch.
duplicate_match <- duplicated(audit[resolved, c("game_id", "feed_play_id")]) |
  duplicated(audit[resolved, c("game_id", "feed_play_id")], fromLast = TRUE)
if (any(duplicate_match)) {
  bad <- which(resolved)[duplicate_match]
  audit$status[bad] <- "unresolved"
  audit$reason[bad] <- "Multiple original rows map to the same feed pitch"
  resolved <- audit$status == "resolved"
  audit[bad, c("bases_changed", "runner_names_changed", "outs_changed",
               "score_changed", "any_change")] <- NA
}

# Verify previously resolved game states are unchanged. Compare by original
# challenge key, not row number, and keep both audit versions if differences
# arise. A change to any earlier resolved state blocks final output.
regression_ok <- TRUE
baseline_resolved <- NA_integer_
baseline_differences <- NA_integer_
if (!is.null(baseline_audit)) {
  keys <- paste(audit$game_id, audit$play_id, audit$pitch_number, sep = "_")
  old_keys <- paste(baseline_audit$game_id, baseline_audit$play_id,
                    baseline_audit$pitch_number, sep = "_")
  if (length(keys) == length(old_keys) && setequal(keys, old_keys) &&
      !anyDuplicated(old_keys)) {
    old <- baseline_audit[match(keys, old_keys), , drop = FALSE]
    previous_ok <- old$status == "resolved"
    compare_cols <- c("new_first", "new_second", "new_third", "new_runners",
                      "new_outs", "new_away_score", "new_home_score", "new_run_diff")
    same <- resolved
    for (col in compare_cols)
      same <- same & same_value(old[[col]], audit[[col]])
    changed_before <- previous_ok & !same
    baseline_resolved <- sum(previous_ok)
    baseline_differences <- sum(changed_before)
    regression_ok <- !any(changed_before)
    if (!regression_ok)
      write.csv(audit[changed_before, , drop = FALSE],
                file.path(audit_dir, "previously_resolved_changes.csv"), row.names = FALSE)
    # Retain the initial audit for the user instead of silently losing it.
    backup_path <- file.path(audit_dir, "game_state_audit_before_v2.rds")
    if (!file.exists(backup_path)) saveRDS(baseline_audit, backup_path)
  } else {
    message("Previous audit keys do not match current raw data; cannot compare.")
    regression_ok <- FALSE
  }
}

# ---- 6. Regression fixture: the 76 originally unresolved diagnostic rows ----
# Independently replayed from unresolved_diagnostics.json. These values are
# used only for verification, never to construct or overwrite any game state.
diagnostic_fixture <- read.csv("tests/expected_states.csv", na.strings="", fileEncoding="UTF-8")
# Refreshed feeds may now use the canonical ID for both keys.
canonical <- paste(diagnostic_fixture$game_id, diagnostic_fixture$feed_play_id, sep="_")
stored <- paste(diagnostic_fixture$game_id, diagnostic_fixture$play_id, sep="_")
available <- paste(audit$game_id, audit$play_id, sep="_")
use_feed <- !stored %in% available & canonical %in% available
diagnostic_fixture$play_id[use_feed] <- diagnostic_fixture$feed_play_id[use_feed]
fixture_keys <- paste(diagnostic_fixture$game_id, diagnostic_fixture$play_id, sep = "_")
game_keys <- paste(audit$game_id, audit$play_id, sep = "_")
fixture_ix <- match(fixture_keys, game_keys)
diagnostic_cases_checked <- sum(!is.na(fixture_ix))
fixture_ok <- !is.na(fixture_ix)
fixture_ok[fixture_ok] <- resolved[fixture_ix[fixture_ok]]
for (col in setdiff(names(diagnostic_fixture), c("game_id", "play_id"))) {
  present <- which(!is.na(fixture_ix))
  fixture_ok[present] <- fixture_ok[present] &
    same_value(diagnostic_fixture[[col]][present], audit[[col]][fixture_ix[present]])
}
diagnostic_case_mismatches <- sum(!fixture_ok)
diagnostics_ok <- all(fixture_ok)
if (!diagnostics_ok)
  write.csv(diagnostic_fixture[!fixture_ok, , drop = FALSE],
            file.path(audit_dir, "diagnostic_fixture_mismatches.csv"), row.names = FALSE)

# ---- 7. Save audit and report changes -------------------------------------
stopifnot(nrow(audit) == nrow(raw), all(!is.na(audit$status)))
saveRDS(audit, file.path(audit_dir, "game_state_audit.rds"))
write.csv(audit, file.path(audit_dir, "game_state_audit.csv"), row.names = FALSE)
write.csv(audit[!resolved, , drop = FALSE],
          file.path(audit_dir, "unresolved_game_states.csv"), row.names = FALSE)

summary_07 <- data.frame(
  total_challenges = nrow(audit),
  games = length(games),
  resolved = sum(resolved),
  unresolved = sum(!resolved),
  verified_context_matches = sum(audit$match_method == "verified_context" & resolved, na.rm = TRUE),
  previously_resolved = baseline_resolved,
  previously_resolved_changes = baseline_differences,
  diagnostic_cases_checked = diagnostic_cases_checked,
  diagnostic_case_mismatches = diagnostic_case_mismatches,
  bases_changed = sum(audit$bases_changed, na.rm = TRUE),
  runner_names_changed = sum(audit$runner_names_changed, na.rm = TRUE),
  outs_changed = sum(audit$outs_changed, na.rm = TRUE),
  score_changed = sum(audit$score_changed, na.rm = TRUE),
  any_state_changed = sum(audit$any_change, na.rm = TRUE),
  changed_overturned = sum(audit$any_change & audit$overturned, na.rm = TRUE)
)
print(summary_07, row.names = FALSE)
write.csv(summary_07, file.path(audit_dir, "game_state_summary.csv"), row.names = FALSE)
if (any(!resolved)) {
  cat("\nUnresolved reasons:\n")
  print(sort(table(audit$reason[!resolved]), decreasing = TRUE))
}

# Known discrepancies identified during your earlier manual validation.
known <- data.frame(
  game_id = c(825072L, 823627L),
  play_id = c("272d90fb-7629-3705-b282-6bb61c4a0c81",
              "0fffdaa8-4365-3897-b104-2afab33e92a8"),
  expected = c("2B only", "Loaded")
)
known_ok <- TRUE
for (j in seq_len(nrow(known))) {
  ix <- which(audit$game_id == known$game_id[j] & audit$play_id == known$play_id[j])
  if (length(ix)) {
    print(audit[ix, c("batter", "old_runners", "new_runners", "status", "reason")],
          row.names = FALSE)
    if (length(ix) != 1L || !isTRUE(audit$new_runners[ix] == known$expected[j]))
      known_ok <- FALSE
  }
}

# Do not pass unverified rows into 04: its NA runner handling can interpret
# unresolved occupancy as "Empty". Only publish the reconstruction when
# all rows are resolved and both known cases (if present) reproduce.
if (all(resolved) && known_ok && regression_ok && diagnostics_ok) {
  corrected <- raw
  corrected$runner_on_first <- audit$new_first
  corrected$runner_on_second <- audit$new_second
  corrected$runner_on_third <- audit$new_third
  corrected$outs <- audit$new_outs
  corrected$away_score_before <- audit$new_away_score
  corrected$home_score_before <- audit$new_home_score
  corrected$score_differential <- audit$new_run_diff
  # Raw data may already have a derived runners label.
  if ("runners" %in% names(corrected)) corrected$runners <- audit$new_runners
  stopifnot(nrow(corrected) == nrow(raw),
            identical(corrected$play_id, raw$play_id),
            identical(corrected$overturned, raw$overturned),
            all(corrected$outs %in% 0:2),
            all(corrected$away_score_before >= 0),
            all(corrected$home_score_before >= 0))
  saveRDS(corrected, corrected_path)
  message("Corrected raw table saved: ", corrected_path)
} else {
  message("Audit saved; corrected raw table NOT written. Review unresolved rows / regression checks first.")
  if (file.exists(corrected_path))
    message("WARNING: An older corrected file exists; do not use it for this run.")
}
message("Original raw table was not modified.")

stopifnot(all(resolved),known_ok,regression_ok,diagnostics_ok)
