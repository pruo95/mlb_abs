#install.packages(c("httr", "jsonlite", "dplyr", "purrr", "tidyr"))

library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(tidyr)

#schedule_url <- "https://statsapi.mlb.com/api/v1/schedule?sportId=1&season=2026&gameType=S"
#
#schedule <- GET(schedule_url) |>
#  content("text") |>
#  fromJSON(flatten = TRUE)
#
#game_pks <- schedule$dates$games |> 
#  unlist(recursive = FALSE) |> 
#  map_dbl("gamePk")
#
#schedule_url <- paste0(
#  "https://statsapi.mlb.com/api/v1/schedule?",
#  "sportId=1&gameType=S&startDate=2026-02-20&endDate=2026-03-30"
#)
#
#schedule <- GET(schedule_url) |>
#  content("text") |>
#  fromJSON(flatten = TRUE)
#
#schedule$totalGames
#schedule$totalEvents
#
#length(schedule$dates)
#
#schedule$dates[[1]]$games[[1]]$gamePk
#
#str(schedule$dates)
#
#schedule$dates$games.gamePk

library(httr)
library(jsonlite)

schedule_url <- paste0(
  "https://statsapi.mlb.com/api/v1/schedule?",
  "sportId=1&gameType=S",
  "&startDate=2026-02-20",
  "&endDate=2026-03-30",
  "&hydrate=game"
)

schedule <- GET(schedule_url) |>
  content("text", encoding = "UTF-8") |>
  fromJSON(flatten = FALSE)

str(schedule$dates, max.level = 2)

game_pks <- schedule$dates$games |>
  bind_rows() |>
  pull(gamePk)

length(game_pks)
head(game_pks)

all_games <- schedule$dates$games |> bind_rows()

head(all_games[, c("gamePk", "gameDate")])

#get_abs_challenges <- function(game_pk){
#  
#  url <- paste0(
#    "https://statsapi.mlb.com/api/v1.1/game/",
#    game_pk,
#    "/feed/live"
#  )
#  
#  game <- GET(url) |>
#    content("text", encoding = "UTF-8") |>
#    fromJSON(flatten = TRUE)
#  
#  plays <- game$liveData$plays$allPlays
#  if(length(plays) == 0) return(NULL)
#  
#  home_team <- game$gameData$teams$home$name
#  away_team <- game$gameData$teams$away$name
#  
#  home_id <- game$gameData$teams$home$id
#  away_id <- game$gameData$teams$away$id
#  
#  abs_rows <- map_dfr(seq_len(nrow(plays)), function(i){
#    
#    play <- plays[i,]
#    pitches <- bind_rows(play$playEvents)
#    
#    if(!"reviewDetails.reviewType" %in% names(pitches)) return(NULL)
#    
#    catcher_name <- NA
#    if("matchup.catcher.fullName" %in% names(play)){
#      catcher_name <- play$matchup.catcher.fullName
#    }
#    
#    pitches |>
#      filter(!is.na(reviewDetails.reviewType)) |>
#      mutate(
#        
#        gamePk = game_pk,
#        
#        inning = play$about.inning,
#        inning_half = play$about.halfInning,
#        
#        batter = play$matchup.batter.fullName,
#        pitcher = play$matchup.pitcher.fullName,
#        catcher = catcher_name,
#        
#        balls = play$count.balls,
#        strikes = play$count.strikes,
#        
#        batting_team =
#          ifelse(play$about.halfInning == "top", away_team, home_team),
#        
#        fielding_team =
#          ifelse(play$about.halfInning == "top", home_team, away_team),
#        
#        challenge_team =
#          ifelse(reviewDetails.challengeTeamId == home_id, home_team,
#                 ifelse(reviewDetails.challengeTeamId == away_id, away_team, NA))
#      )
#    
#  })
#  
#  if(nrow(abs_rows) == 0) return(NULL)
#  
#  abs_rows <- abs_rows |>
#    mutate(
#      
#      px = pitchData.coordinates.pX,
#      pz = pitchData.coordinates.pZ,
#      zone = pitchData.zone,
#      
#      called_strike = details.description == "Called Strike",
#      
#      sz_top = pitchData.strikeZoneTop,
#      sz_bot = pitchData.strikeZoneBottom,
#      
#      distance_from_zone = pmax(
#        abs(px) - 0.7083,
#        sz_bot - pz,
#        pz - sz_top,
#        0
#      )
#    )
#  
#  abs_rows |>
#    select(
#      gamePk,
#      inning,
#      inning_half,
#      batting_team,
#      fielding_team,
#      batter,
#      pitcher,
#      catcher,
#      balls,
#      strikes,
#      pitchNumber,
#      pitch_type = details.type.description,
#      description = details.description,
#      call = details.code,
#      called_strike,
#      px,
#      pz,
#      zone,
#      distance_from_zone,
#      review_type = reviewDetails.reviewType,
#      overturned = reviewDetails.isOverturned,
#      challenge_team
#    )
#}
#
#test <- get_abs_challenges(game_pks[1])
#
#print(test)
#
#abs_dataset <- map_dfr(game_pks, get_abs_challenges)
#
#nrow(abs_dataset)
#head(abs_dataset)