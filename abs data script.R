library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(tidyr)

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

game_pks <- schedule$dates$games |>
  bind_rows() |>
  pull(gamePk)

get_abs_challenges <- function(game_pk){
  
  url <- paste0(
    "https://statsapi.mlb.com/api/v1.1/game/",
    game_pk,
    "/feed/live"
  )
  
  game <- GET(url) |>
    content("text", encoding = "UTF-8") |>
    fromJSON(flatten = TRUE)
  
  plays <- game$liveData$plays$allPlays
  if(length(plays) == 0) return(NULL)
  
  home_team <- game$gameData$teams$home$name
  away_team <- game$gameData$teams$away$name
  
  # -----------------------------
  # Catchers
  # -----------------------------
  home_players <- game$liveData$boxscore$teams$home$players
  away_players <- game$liveData$boxscore$teams$away$players
  
  get_catcher <- function(players){
    players |>
      purrr::map_chr(~{
        if(!is.null(.x$position$abbreviation) && .x$position$abbreviation == "C"){
          .x$person$fullName
        } else {
          NA_character_
        }
      }) |>
      na.omit() |>
      dplyr::first()
  }
  
  home_catcher <- get_catcher(home_players)
  away_catcher <- get_catcher(away_players)
  
  home_id <- game$gameData$teams$home$id
  away_id <- game$gameData$teams$away$id
  
  abs_rows <- map_dfr(seq_len(nrow(plays)), function(i){
    
    play <- plays[i,]
    
    events <- bind_rows(play$playEvents)
    if(nrow(events) == 0) return(NULL)
    
    events <- events |> mutate(event_index = row_number())
    
    challenge_rows <- list()
    
    # -----------------------------
    # Case 1 / 2: structured review
    # -----------------------------
    if("reviewDetails.reviewType" %in% names(events)){
      
      review_rows <- which(!is.na(events$reviewDetails.reviewType))
      
      for(r in review_rows){
        
        pitch_row <- events |> filter(event_index == r - 1 & type == "pitch")
        
        if(nrow(pitch_row) == 0){
          pitch_row <- events |> slice(1)
        }
        
        review_event <- events[r,]
        
        # ✅ FIX 1: force challengeTeamId to length 1
        challenge_team_id <- review_event$reviewDetails.challengeTeamId
        if (is.null(challenge_team_id) || length(challenge_team_id) == 0) {
          challenge_team_id <- NA_integer_
        }
        
        challenge_rows[[length(challenge_rows)+1]] <-
          pitch_row |>
          mutate(
            review_type = review_event$reviewDetails.reviewType,
            overturned = review_event$reviewDetails.isOverturned,
            challenge_team = case_when(
              challenge_team_id == home_id ~ home_team,
              challenge_team_id == away_id ~ away_team,
              TRUE ~ NA_character_
            )
          )
      }
    }
    
    # -----------------------------
    # Case 3: text-only challenge
    # -----------------------------
    if(!is.null(play$result.description) &&
       grepl("challenged", play$result.description, ignore.case = TRUE)){
      
      pitch_row <- events |> filter(type == "pitch") |> tail(1)
      if(nrow(pitch_row) == 0){
        pitch_row <- events |> slice(1)
      }
      
      challenge_rows[[length(challenge_rows)+1]] <- pitch_row |> mutate(
        review_type = "ABSChallenge",
        overturned = grepl("overturned", play$result.description, ignore.case = TRUE),
        challenge_team = NA_character_
      )
    }
    
    if(length(challenge_rows) == 0) return(NULL)
    
    bind_rows(challenge_rows) |>
      mutate(
        gamePk = game_pk,
        inning = play$about.inning,
        inning_half = play$about.halfInning,
        batter = play$matchup.batter.fullName,
        pitcher = play$matchup.pitcher.fullName,
        catcher = ifelse(play$about.halfInning == "top", home_catcher, away_catcher),
        balls = play$count.balls,
        strikes = play$count.strikes,
        batting_team = ifelse(play$about.halfInning == "top", away_team, home_team),
        fielding_team = ifelse(play$about.halfInning == "top", home_team, away_team)
      )
    
  })
  
  if(is.null(abs_rows) || nrow(abs_rows) == 0) return(NULL)
  
  # -----------------------------
  # Ensure columns exist
  # -----------------------------
  required_cols <- c(
    "pitchData.coordinates.pX",
    "pitchData.coordinates.pZ",
    "pitchData.zone",
    "pitchData.strikeZoneTop",
    "pitchData.strikeZoneBottom"
  )
  
  missing_cols <- setdiff(required_cols, names(abs_rows))
  
  if(length(missing_cols) > 0){
    abs_rows[missing_cols] <- NA
  }
  
  # -----------------------------
  # Compute metrics
  # -----------------------------
  abs_rows <- abs_rows |>
    mutate(
      px = pitchData.coordinates.pX,
      pz = pitchData.coordinates.pZ,
      zone = pitchData.zone,
      called_strike = details.code == "C",
      sz_top = pitchData.strikeZoneTop,
      sz_bot = pitchData.strikeZoneBottom,
      distance_from_zone = pmax(
        abs(px) - 0.7083,
        sz_bot - pz,
        pz - sz_top,
        0
      )
    )
  
  abs_rows |>
    select(
      gamePk,
      inning,
      inning_half,
      batting_team,
      fielding_team,
      batter,
      pitcher,
      catcher,
      balls,
      strikes,
      pitchNumber,
      pitch_type = details.type.description,
      description = details.description,
      call = details.code,
      called_strike,
      px,
      pz,
      zone,
      distance_from_zone,
      review_type,
      overturned,
      challenge_team
    )
}

# -----------------------------
# Build dataset
# -----------------------------
possibly_get_abs <- purrr::possibly(get_abs_challenges, otherwise = NULL)

abs_dataset <- purrr::imap_dfr(game_pks, function(pk, i) {
  cat("Processing game", i, "PK:", pk, "\n")
  
  result <- possibly_get_abs(pk)
  
  if (is.null(result)) {
    cat("⚠️ Failed game:", pk, "\n")
  }
  
  result
})

# -----------------------------
# ✅ FIX 2: safer fill using coalesce
# -----------------------------
abs_dataset <- abs_dataset |>
  mutate(
    original_called_strike =
      ifelse(overturned, !called_strike, called_strike),
    
    challenge_team = coalesce(
      challenge_team,
      ifelse(original_called_strike, batting_team, fielding_team)
    )
  ) |>
  select(-original_called_strike)