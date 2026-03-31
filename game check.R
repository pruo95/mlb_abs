library(httr)
library(jsonlite)
library(dplyr)
library(purrr)

game_pk <- 831829

url <- paste0(
  "https://statsapi.mlb.com/api/v1.1/game/",
  game_pk,
  "/feed/live"
)

game <- GET(url) |>
  content("text", encoding = "UTF-8") |>
  fromJSON(flatten = TRUE)

plays <- game$liveData$plays$allPlays

events <- map_dfr(seq_len(nrow(plays)), function(i){
  
  play <- plays[i,]
  
  bind_rows(play$playEvents) |>
    mutate(
      play_index = i,
      inning = play$about.inning,
      half = play$about.halfInning,
      batter = play$matchup.batter.fullName,
      pitcher = play$matchup.pitcher.fullName
    )
  
})

pitch_table <- events |>
  mutate(
    pitch_number = pitchNumber,
    event_type = type,
    description = details.description,
    call = details.code,
    review_type = reviewDetails.reviewType,
    overturned = reviewDetails.isOverturned,
    px = pitchData.coordinates.pX,
    pz = pitchData.coordinates.pZ
  ) |>
  select(
    play_index,
    inning,
    half,
    batter,
    pitcher,
    pitch_number,
    event_type,
    description,
    call,
    review_type,
    overturned,
    px,
    pz
  )

pitch_table |>
  filter(!is.na(review_type))

pitch_table |>
  arrange(play_index, pitch_number) |>
  print(n = 200)


plays[5, c(
  "about.inning", "about.halfInning", "matchup.batter.fullName", "matchup.pitcher.fullName", "result.description"
)]
