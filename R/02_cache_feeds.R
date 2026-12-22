library(httr2)
get_game_feed <- function(game_id) {

  url <- paste0(
    "https://statsapi.mlb.com/api/v1.1/game/",
    game_id,
    "/feed/live"
  )

  request(url) %>%
    req_retry(max_tries = 3) %>%
    req_timeout(30) %>%
    req_perform() %>%
    resp_body_json(simplifyVector = FALSE)
}


ids <- readRDS("data/raw/schedule.rds")$game_id
for (id in ids) {
  path <- file.path("data/raw/game_feeds", paste0(id, ".rds"))
  if (file.exists(path)) next
  message("Downloading ", id)
  Sys.sleep(0.5)
  feed <- get_game_feed(id)
  stopifnot(isTRUE(feed$gamePk == id), length(feed$liveData$plays$allPlays)>0)
  tmp <- tempfile(tmpdir=dirname(path))
  saveRDS(feed, tmp)
  stopifnot(file.rename(tmp,path))
}
