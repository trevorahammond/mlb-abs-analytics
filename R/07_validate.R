library(tidyverse)
# Run from ABS-Analytics-Project. Read-only; no network requests.
abs_audit <- local({
  d <- readRDS('data/database/test_abs.rds')
  stopifnot(nrow(d)>0)
  key <- d[c('game_id','play_id','pitch_number')]
  b <- d$balls_before_pitch; s <- d$strikes_before_pitch
  valid_step <- function(bb, ss) (bb-b==1 & ss==s) | (ss-s==1 & bb==b)
  diff <- ifelse(d$half_inning=='top',1,-1)*(d$away_score_before-d$home_score_before)
  eligible <- abs(diff)<=5
  checks <- list(
    missing_key=!complete.cases(key) | trimws(d$play_id)=='',
    duplicate_rows=duplicated(key) | duplicated(key,fromLast=TRUE),
    invalid_outs=!(d$outs %in% 0:2),
    invalid_count=!(b %in% 0:3 & s %in% 0:2),
    invalid_original=!valid_step(d$balls_after_pitch,d$strikes_after_pitch),
    invalid_review=!valid_step(d$balls_after_challenge,d$strikes_after_challenge),
    inconsistent_reversal=d$overturned != (d$balls_after_pitch!=d$balls_after_challenge),
    invalid_half=!(d$half_inning %in% c('top','bottom')),
    score_mismatch=diff!=d$batting_run_diff,
    missing_eligible_ais=eligible & is.na(d$abs_impact_score),
    upheld_nonzero=!d$overturned & d$abs_impact_score!=0,
    invalid_ais=d$abs_impact_score < -100 | d$abs_impact_score > 100)
  flags <- as.data.frame(checks)
  cat('Rows:',nrow(d),' Games:',length(unique(d$game_id)),' Eligible with AIS:',sum(eligible & !is.na(d$abs_impact_score),na.rm=TRUE),'\n')
  print(data.frame(flagged=colSums(flags,na.rm=TRUE),unknown=colSums(is.na(flags))))
  cat('Recorded outs by reviewed outcome (diagnostic only):\n')
  print(table(d$outs,ifelse(d$strikes_after_challenge==3,'strikeout','other'),useNA='ifany'))
  cat('Review source by outcome:\n'); print(table(d$review_source,d$overturned,useNA='ifany'))
  stopifnot(!any(flags,na.rm=TRUE), !anyNA(flags[names(flags)!="invalid_ais"]),
            !anyNA(d$overturned), !anyNA(d$challenge_side),
            all(d$challenge_side %in% c("Offense","Defense")))
  expected <- ifelse(!d$overturned,0,100*(d$corrected_wp-d$original_wp)*
                       ifelse(d$challenge_side=="Defense",-1,1))
  stopifnot(identical(is.na(expected),is.na(d$abs_impact_score)),
            all(abs(expected-d$abs_impact_score)<1e-8,na.rm=TRUE))
  print(d %>% filter(abs_impact_score<0) %>% select(game_id,challenging_player,abs_impact_score))
  list(flags=flags)
})
