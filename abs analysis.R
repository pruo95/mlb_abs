library(dplyr)

team_challenges <- abs_dataset |>
  arrange(gamePk, challenge_team, inning, pitchNumber) |>
  group_by(gamePk, challenge_team) |>
  mutate(
    challenge_number = row_number(),
    failed = !overturned,
    failed_cum = cumsum(failed)
  ) |>
  ungroup()

# average inning of a teams's first challenge

first_challenge <- team_challenges |>
  filter(challenge_number == 1) |>
  group_by(challenge_team) |>
  summarise(
    avg_first_challenge_inning = mean(inning, na.rm = TRUE),
    games_with_challenge = n()
  ) |>
  arrange(avg_first_challenge_inning)

# Average inning when a team runs out of challenges

run_out_inning <- team_challenges |>
  filter(failed_cum == 2) |>
  group_by(challenge_team) |>
  summarise(
    avg_run_out_inning = mean(inning, na.rm = TRUE),
    times_ran_out = n()
  ) |>
  arrange(avg_run_out_inning)

# Challenges per game and challenges remaining

team_game_summary <- team_challenges |>
  group_by(gamePk, challenge_team) |>
  summarise(
    total_challenges = n(),
    failed_challenges = sum(!overturned),
    .groups = "drop"
  ) |>
  mutate(
    challenges_remaining = pmax(2 - failed_challenges, 0)
  )

team_usage <- team_game_summary |>
  group_by(challenge_team) |>
  summarise(
    avg_challenges_per_game = mean(total_challenges),
    avg_challenges_remaining = mean(challenges_remaining),
    games = n()
  ) |>
  arrange(desc(avg_challenges_per_game))

