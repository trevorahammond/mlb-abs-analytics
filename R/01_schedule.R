library(tidyverse)
library(httr2)
dir.create("data/raw/game_feeds", recursive=TRUE, showWarnings=FALSE)
dir.create("data/cleaned", recursive=TRUE, showWarnings=FALSE)
dir.create("data/database", recursive=TRUE, showWarnings=FALSE)
get_games <- function(start_date, end_date){

url <- "https://statsapi.mlb.com/api/v1/schedule"

response <- request(url) |>
  req_url_query(
    sportId = 1,
    startDate = start_date,
    endDate = end_date
  ) |>
  req_retry(max_tries=3) |> req_timeout(60) |> req_perform()

data <- resp_body_json(response)

games <- map_dfr(data$dates, function(x) {


  map_dfr(x$games, function(game) {

    tibble(
      game_id = game$gamePk,
      game_date = game$officialDate,
      away_team = game$teams$away$team$name,
      home_team = game$teams$home$team$name
    )

  })

})

  return(games)

}

games <- get_games(
  "2026-03-25",
  "2026-07-13"
)




stopifnot(nrow(games)>0, !anyNA(games$game_id))
saveRDS(distinct(games, game_id, .keep_all=TRUE), "data/raw/schedule.rds")
