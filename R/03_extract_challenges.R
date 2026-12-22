library(tidyverse)
# Preserve the movement-based first pass for the before/after audit only.
# Stage 04 reconstructs the actual runner positions before scoring.
games <- readRDS("data/raw/schedule.rds")
get_base_state_before_challenge <- function(review_play, review_event) {

  # Find the challenged pitch
  challenge_index <- which(
    map_lgl(
      review_play$playEvents,
      ~ identical(.x$playId, review_event$playId)
    )
  )

  # Start with empty bases
  runner_first <- NA_character_
  runner_second <- NA_character_
  runner_third <- NA_character_

  # Look through runners associated with the play
  for (runner in review_play$runners) {

    movement <- runner$movement
    player <- runner$details$runner$fullName

    # Existing runner who started on first
    if (!is.null(movement$start) &&
        movement$start == "1B") {
      runner_first <- player
    }

    # Existing runner who started on second
    if (!is.null(movement$start) &&
        movement$start == "2B") {
      runner_second <- player
    }

    # Existing runner who started on third
    if (!is.null(movement$start) &&
        movement$start == "3B") {
      runner_third <- player
    }
  }

  tibble(
    runner_first = runner_first,
    runner_second = runner_second,
    runner_third = runner_third
  )
}


get_score_before_play <- function(game_data, play_index) {

  # If this is the first play of the game
  if (play_index == 1) {

    return(tibble(
      away_score_before = 0,
      home_score_before = 0
    ))

  }

  # Get the previous play
  previous_play <- game_data$liveData$plays$allPlays[[play_index - 1]]

  tibble(
    away_score_before = previous_play$result$awayScore,
    home_score_before = previous_play$result$homeScore
  )
}

get_count_before_pitch <- function(event) {

  balls_after <- event$count$balls
  strikes_after <- event$count$strikes

  # Start with the count after the pitch
  balls_before <- balls_after
  strikes_before <- strikes_after

  # If the pitch was called a ball,
  # remove that ball to get the pre-pitch count
  if (isTRUE(event$details$isBall)) {
    balls_before <- balls_after - 1
  }

  # If the pitch was called a strike,
  # remove that strike to get the pre-pitch count
  if (isTRUE(event$details$isStrike)) {
    strikes_before <- strikes_after - 1
  }

  tibble(
    balls_before_pitch = balls_before,
    strikes_before_pitch = strikes_before
  )
}


get_abs_challenges <- function(game_data, game_id) {

  challenges <- map_dfr(
    seq_along(game_data$liveData$plays$allPlays),
    function(i) {

      play <- game_data$liveData$plays$allPlays[[i]]

      score_before <- get_score_before_play(
        game_data,
        i
      )


      # ============================================================
      # CASE 1: REVIEW ATTACHED TO EVENT
      # ============================================================

      event_reviews <- map_dfr(
        play$playEvents,
        function(event) {

          if (!isTRUE(event$details$hasReview) ||
              !isTRUE(event$reviewDetails$reviewType == "MJ")) {
            return(tibble())
          }

          base_state <- get_base_state_before_challenge(
            play,
            event
          )

          count_before <- get_count_before_pitch(
            event
          )

          tibble(

            # -------------------------
            # GAME INFORMATION
            # -------------------------

            game_id = game_id,
            game_date = game_data$gameData$datetime$officialDate,
            away_team = game_data$gameData$teams$away$name,
            home_team = game_data$gameData$teams$home$name,

            # -------------------------
            # GAME SITUATION
            # -------------------------

            inning = play$about$inning,
            half_inning = play$about$halfInning,
            outs = event$count$outs,

            away_score_before =
              score_before$away_score_before,

            home_score_before =
              score_before$home_score_before,

            away_score =
              play$result$awayScore,

            home_score =
              play$result$homeScore,

            score_differential = ifelse(
              play$about$halfInning == "top",
              score_before$away_score_before -
                score_before$home_score_before,
              score_before$home_score_before -
                score_before$away_score_before
            ),

            runner_on_first =
              base_state$runner_first,

            runner_on_second =
              base_state$runner_second,

            runner_on_third =
              base_state$runner_third,

            balls_before_pitch =
              count_before$balls_before_pitch,

            strikes_before_pitch =
              count_before$strikes_before_pitch,

            balls_after_pitch =
              event$count$balls +
              ifelse(
                isTRUE(event$reviewDetails$isOverturned) &&
                  event$details$code == "C",
                1,
                ifelse(
                  isTRUE(event$reviewDetails$isOverturned) &&
                    event$details$code == "B",
                  -1,
                  0
                )
              ),

            strikes_after_pitch =
              event$count$strikes +
              ifelse(
                isTRUE(event$reviewDetails$isOverturned) &&
                  event$details$code == "B",
                1,
                ifelse(
                  isTRUE(event$reviewDetails$isOverturned) &&
                    event$details$code == "C",
                  -1,
                  0
                )
              ),

            balls_after_challenge =
              event$count$balls,

            strikes_after_challenge =
              event$count$strikes,

            # -------------------------
            # PLAY / PITCH
            # -------------------------

            play_id = event$playId,
            pitch_number = event$pitchNumber,

            # -------------------------
            # PLAYERS
            # -------------------------

            batter = play$matchup$batter$fullName,
            pitcher = play$matchup$pitcher$fullName,

            # -------------------------
            # UMPIRE
            # -------------------------

            umpire =
              game_data$liveData$boxscore$officials[
                map_lgl(
                  game_data$liveData$boxscore$officials,
                  ~ .x$officialType == "Home Plate"
                )
              ][[1]]$official$fullName,

            # -------------------------
            # ORIGINAL CALL
            # -------------------------

            final_decision =
              event$details$description,

            decision_code =
              event$details$code,

            # -------------------------
            # CHALLENGE RESULT
            # -------------------------

            overturned =
              event$reviewDetails$isOverturned,

            successful =
              as.integer(
                event$reviewDetails$isOverturned
              ),

            # -------------------------
            # CHALLENGE INFORMATION
            # -------------------------

            challenge_team_id =
              event$reviewDetails$challengeTeamId,

            challenging_team =
              ifelse(isTRUE(event$reviewDetails$challengeTeamId
                            == game_data$gameData$teams$away$id),
                     game_data$gameData$teams$away$name,
                     game_data$gameData$teams$home$name),

            challenging_player =
              event$reviewDetails$player$fullName,

            review_type =
              event$reviewDetails$reviewType,

            # -------------------------
            # PITCH INFORMATION
            # -------------------------

            pitch_type =
              event$details$type$description,

            release_speed =
              event$pitchData$startSpeed,

            plate_x =
              event$pitchData$coordinates$pX,

            plate_z =
              event$pitchData$coordinates$pZ,

            # -------------------------
            # PLAY RESULT
            # -------------------------

            play_result =
              play$result$event,

            rbi =
              play$result$rbi,

            # -------------------------
            # REVIEW SOURCE
            # -------------------------

            review_source = "event"
          )
        }
      )


      # ============================================================
      # CASE 2: REVIEW ATTACHED TO PLAY
      # ============================================================

      play_review <- tibble()

      if (
        isTRUE(play$about$hasReview) &&
        identical(
          play$reviewDetails$reviewType,
          "MJ"
        )
      ) {

        # --------------------------------
        # Find all actual pitch events
        # --------------------------------

        pitch_events <- play$playEvents[
          map_lgl(
            play$playEvents,
            ~ !is.null(.x$pitchNumber)
          )
        ]

        # --------------------------------
        # Make sure a pitch exists
        # --------------------------------

        if (length(pitch_events) > 0) {

          # Last pitch is the challenged pitch
          review_event <- pitch_events[[length(pitch_events)]]

          base_state <- get_base_state_before_challenge(
            play,
            review_event
          )

          count_before <- get_count_before_pitch(
            review_event
          )

          play_review <- tibble(

            # -------------------------
            # GAME INFORMATION
            # -------------------------

            game_id = game_id,
            game_date = game_data$gameData$datetime$officialDate,
            away_team = game_data$gameData$teams$away$name,
            home_team = game_data$gameData$teams$home$name,

            # -------------------------
            # GAME SITUATION
            # -------------------------

            inning = play$about$inning,
            half_inning = play$about$halfInning,
            outs = review_event$count$outs,

            away_score_before =
              score_before$away_score_before,

            home_score_before =
              score_before$home_score_before,

            away_score =
              play$result$awayScore,

            home_score =
              play$result$homeScore,

            score_differential = ifelse(
              play$about$halfInning == "top",
              score_before$away_score_before -
                score_before$home_score_before,
              score_before$home_score_before -
                score_before$away_score_before
            ),

            runner_on_first =
              base_state$runner_first,

            runner_on_second =
              base_state$runner_second,

            runner_on_third =
              base_state$runner_third,

            balls_before_pitch =
              count_before$balls_before_pitch,

            strikes_before_pitch =
              count_before$strikes_before_pitch,

            balls_after_pitch =
              review_event$count$balls +
              ifelse(
                isTRUE(play$reviewDetails$isOverturned) &&
                  review_event$details$code == "C",
                1,
                ifelse(
                  isTRUE(play$reviewDetails$isOverturned) &&
                    review_event$details$code == "B",
                  -1,
                  0
                )
              ),

            strikes_after_pitch =
              review_event$count$strikes +
              ifelse(
                isTRUE(play$reviewDetails$isOverturned) &&
                  review_event$details$code == "B",
                1,
                ifelse(
                  isTRUE(play$reviewDetails$isOverturned) &&
                    review_event$details$code == "C",
                  -1,
                  0
                )
              ),

            balls_after_challenge =
              review_event$count$balls,




            strikes_after_challenge =
              review_event$count$strikes,

            # -------------------------
            # PLAY / PITCH
            # -------------------------

            play_id =
              review_event$playId,

            pitch_number =
              review_event$pitchNumber,

            # -------------------------
            # PLAYERS
            # -------------------------

            batter =
              play$matchup$batter$fullName,

            pitcher =
              play$matchup$pitcher$fullName,

            # -------------------------
            # UMPIRE
            # -------------------------

            umpire =
              game_data$liveData$boxscore$officials[
                map_lgl(
                  game_data$liveData$boxscore$officials,
                  ~ .x$officialType == "Home Plate"
                )
              ][[1]]$official$fullName,

            # -------------------------
            # ORIGINAL CALL
            # -------------------------

            final_decision =
              review_event$details$description,

            decision_code =
              review_event$details$code,

            # -------------------------
            # CHALLENGE RESULT
            # -------------------------

            overturned =
              play$reviewDetails$isOverturned,

            successful =
              as.integer(
                play$reviewDetails$isOverturned
              ),

            # -------------------------
            # CHALLENGE INFORMATION
            # -------------------------

            challenge_team_id =
              play$reviewDetails$challengeTeamId,

            challenging_team =
              ifelse(isTRUE(play$reviewDetails$challengeTeamId
                            == game_data$gameData$teams$away$id),
                     game_data$gameData$teams$away$name,
                     game_data$gameData$teams$home$name),

            challenging_player =
              play$reviewDetails$player$fullName,

            review_type =
              play$reviewDetails$reviewType,

            # -------------------------
            # PITCH INFORMATION
            # -------------------------

            pitch_type =
              review_event$details$type$description,

            release_speed =
              review_event$pitchData$startSpeed,

            plate_x =
              review_event$pitchData$coordinates$pX,

            plate_z =
              review_event$pitchData$coordinates$pZ,

            # -------------------------
            # PLAY RESULT
            # -------------------------

            play_result =
              play$result$event,

            rbi =
              play$result$rbi,

            # -------------------------
            # REVIEW SOURCE
            # -------------------------

            review_source = "play"
          )
        }
      }


      # ============================================================
      # COMBINE BOTH CASES
      # ============================================================

      bind_rows(
        event_reviews,
        play_review
      )
    }
  )

  return(challenges)
}


abs_table_raw <- map_dfr(games$game_id, function(id) {
  feed <- readRDS(file.path("data/raw/game_feeds",paste0(id,".rds")))
  stopifnot(isTRUE(feed$gamePk == id))
  get_abs_challenges(feed,id)
}) %>% mutate(challenge_id=paste(game_id, play_id, pitch_number, sep="_"))
stopifnot(nrow(abs_table_raw)>0, !anyDuplicated(abs_table_raw$challenge_id))
saveRDS(abs_table_raw,"data/raw/abs_table_raw.rds")
