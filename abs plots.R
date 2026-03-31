library(ggplot2)

##### first challenge

ggplot(first_challenge,
       aes(x = reorder(challenge_team, avg_first_challenge_inning),
           y = avg_first_challenge_inning)) +
  geom_point(size = 3) +
  geom_segment(aes(xend = challenge_team, y = 0, yend = avg_first_challenge_inning),
               linewidth = 0.5) +
  coord_flip() +
  labs(
    title = "When Do Teams Use Their First ABS Challenge?",
    x = "",
    y = "Average Inning of First Challenge"
  ) +
  theme_minimal()

### Pretty

library(dplyr)
library(ggplot2)
library(ggimage)
library(tibble)
library(ggpath)
library(mlbplotR)

# -----------------------------
# Step 1: Create team lookup table
# -----------------------------
team_lookup <- tribble(
  ~team, ~abbr, ~primary_color, ~logo_url,
  "Arizona Diamondbacks", "ARI", "#A71930", "https://a.espncdn.com/i/teamlogos/mlb/500/ari.png",
  "Atlanta Braves", "ATL", "#CE1141", "https://a.espncdn.com/i/teamlogos/mlb/500/atl.png",
  "Baltimore Orioles", "BAL", "#DF4601", "https://a.espncdn.com/i/teamlogos/mlb/500/bal.png",
  "Boston Red Sox", "BOS", "#BD3039", "https://a.espncdn.com/i/teamlogos/mlb/500/bos.png",
  "Chicago Cubs", "CHC", "#0E3386", "https://a.espncdn.com/i/teamlogos/mlb/500/chc.png",
  "Chicago White Sox", "CWS", "#27251F", "https://a.espncdn.com/i/teamlogos/mlb/500/cws.png",
  "Cincinnati Reds", "CIN", "#C6011F", "https://a.espncdn.com/i/teamlogos/mlb/500/cin.png",
  "Cleveland Guardians", "CLE", "#00385D", "https://a.espncdn.com/i/teamlogos/mlb/500/cle.png",
  "Colorado Rockies", "COL", "#333366", "https://a.espncdn.com/i/teamlogos/mlb/500/col.png",
  "Detroit Tigers", "DET", "#0C2340", "https://a.espncdn.com/i/teamlogos/mlb/500/det.png",
  "Houston Astros", "HOU", "#EB6E1F", "https://a.espncdn.com/i/teamlogos/mlb/500/hou.png",
  "Kansas City Royals", "KC", "#004687", "https://a.espncdn.com/i/teamlogos/mlb/500/kc.png",
  "Los Angeles Angels", "LAA", "#BA0021", "https://a.espncdn.com/i/teamlogos/mlb/500/laa.png",
  "Los Angeles Dodgers", "LAD", "#005A9C", "https://a.espncdn.com/i/teamlogos/mlb/500/lad.png",
  "Miami Marlins", "MIA", "#00A3E0", "https://a.espncdn.com/i/teamlogos/mlb/500/mia.png",
  "Milwaukee Brewers", "MIL", "#12284B", "https://a.espncdn.com/i/teamlogos/mlb/500/mil.png",
  "Minnesota Twins", "MIN", "#002B5C", "https://a.espncdn.com/i/teamlogos/mlb/500/min.png",
  "New York Mets", "NYM", "#002D72", "https://a.espncdn.com/i/teamlogos/mlb/500/nym.png",
  "New York Yankees", "NYY", "#0C2340", "https://a.espncdn.com/i/teamlogos/mlb/500/nyy.png",
  "Athletics", "ATH", "#003831", "https://a.espncdn.com/i/teamlogos/mlb/500/oak.png",
  "Philadelphia Phillies", "PHI", "#E81828", "https://a.espncdn.com/i/teamlogos/mlb/500/phi.png",
  "Pittsburgh Pirates", "PIT", "#FDB827", "https://a.espncdn.com/i/teamlogos/mlb/500/pit.png",
  "San Diego Padres", "SD", "#2F241D", "https://a.espncdn.com/i/teamlogos/mlb/500/sd.png",
  "San Francisco Giants", "SF", "#FD5A1E", "https://a.espncdn.com/i/teamlogos/mlb/500/sf.png",
  "Seattle Mariners", "SEA", "#0C2C56", "https://a.espncdn.com/i/teamlogos/mlb/500/sea.png",
  "St. Louis Cardinals", "STL", "#C41E3A", "https://a.espncdn.com/i/teamlogos/mlb/500/stl.png",
  "Tampa Bay Rays", "TB", "#092C5C", "https://a.espncdn.com/i/teamlogos/mlb/500/tb.png",
  "Texas Rangers", "TEX", "#003278", "https://a.espncdn.com/i/teamlogos/mlb/500/tex.png",
  "Toronto Blue Jays", "TOR", "#134A8E", "https://a.espncdn.com/i/teamlogos/mlb/500/tor.png",
  "Washington Nationals", "WSH", "#AB0003", "https://a.espncdn.com/i/teamlogos/mlb/500/wsh.png"
)

# -----------------------------
# Step 2: Fix team name mismatches (if needed)
# -----------------------------
team_name_map <- c(
  "D-backs" = "Arizona Diamondbacks",
  "Oakland Athletics" = "Athletics"
)

first_challenge <- first_challenge |>
  mutate(
    challenge_team = recode(challenge_team, !!!team_name_map)
  )

# -----------------------------
# Step 3: Join data
# -----------------------------
plot_data <- first_challenge |>
  left_join(team_lookup, by = c("challenge_team" = "team")) |>
  arrange(avg_first_challenge_inning)

# Optional check
setdiff(unique(plot_data$challenge_team), unique(team_lookup$team))

# -----------------------------
# Step 4: Plot
# -----------------------------
ggplot(plot_data,
       aes(x = avg_first_challenge_inning,
           y = reorder(abbr, avg_first_challenge_inning),
           fill = primary_color)) +
  
  geom_col(width = 0.7, color = "white", linewidth = 0.3) +
  scale_fill_identity() +
  
  geom_from_path(
    aes(
      x = avg_first_challenge_inning + 0.07,
      y = reorder(abbr, avg_first_challenge_inning),
      path = logo_url
    ),
    width = 0.025
  ) +
  
  #geom_text(
  #  aes(label = round(avg_first_challenge_inning, 1)),
  #  hjust = -0.2,
  #  size = 3
  #) +
  
  geom_vline(
    xintercept = mean(plot_data$avg_first_challenge_inning, na.rm = TRUE),
    linetype = "dashed"
  ) +
  
  coord_cartesian(
    xlim = c(0, max(plot_data$avg_first_challenge_inning, na.rm = TRUE) + 1)
  ) +
  
  labs(
    title = "When Do Teams Use Their First ABS Challenge?",
    subtitle = "Average inning of first challenge (Spring Training 2026)",
    x = "Inning",
    y = NULL
  ) +
  
  scale_y_discrete(expand = expansion(add = 1.5)) +
  
  scale_x_continuous(
    breaks = seq(1, 9, by = 1),
    limits = c(0, 10)
  ) +
  
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 15, face = "bold", margin = margin(r = -8)),
    axis.text.x = element_text(size = 13),
    panel.grid.major.y = element_blank(),
    #axis.text.y = element_blank(),
    plot.title = element_text(size = 25, face = "bold"),
    plot.subtitle = element_text(size = 16)
  )

##### run out of challenges

ggplot(run_out_inning,
       aes(x = reorder(challenge_team, avg_run_out_inning),
           y = avg_run_out_inning)) +
  geom_point(size = 3, color = "red") +
  geom_segment(aes(xend = challenge_team, y = 0, yend = avg_run_out_inning),
               linewidth = 0.5) +
  coord_flip() +
  labs(
    title = "When Do Teams Run Out of Challenges?",
    x = "",
    y = "Average Inning of 2nd Failed Challenge"
  ) +
  theme_minimal()

### Pretty

# -----------------------------
# Step 1: Prep data
# -----------------------------
plot_data <- run_out_inning |>
  left_join(team_lookup, by = c("challenge_team" = "team")) |>
  arrange(avg_run_out_inning)

# Optional check for mismatches
setdiff(unique(plot_data$challenge_team), unique(team_lookup$team))

# -----------------------------
# Step 2: Plot
# -----------------------------
ggplot(plot_data,
       aes(x = avg_run_out_inning,
           y = reorder(abbr, avg_run_out_inning),
           fill = primary_color)) +
  
  geom_col(width = 0.7, color = "white", linewidth = 0.3) +
  scale_fill_identity() +
  
  # Logos
  geom_from_path(
    aes(
      x = avg_run_out_inning + 0.1,
      y = reorder(abbr, avg_run_out_inning),
      path = logo_url
    ),
    width = 0.025
  ) +
  
  # Value labels
  #geom_text(
  #  aes(label = round(avg_run_out_inning, 1)),
  #  hjust = -0.2,
  #  size = 3
  #) +
  
  # League average
  geom_vline(
    xintercept = mean(plot_data$avg_run_out_inning, na.rm = TRUE),
    linetype = "dashed"
  ) +
  
  coord_cartesian(
    xlim = c(0, max(plot_data$avg_run_out_inning, na.rm = TRUE) + 1)
  ) +
  
  labs(
    title = "When Do Teams Run Out of ABS Challenges?",
    subtitle = "Average inning of second failed challenge (Spring Training 2026)",
    x = "Inning",
    y = NULL
  ) +
  
  scale_y_discrete(expand = expansion(add = 1.5)) +
  
  scale_x_continuous(
    breaks = seq(1, 9, by = 1),
    limits = c(0, 10)
  ) +
  
  #geom_point(
  #  aes(
  #    x = avg_run_out_inning + 0.15,
  #    size = times_ran_out
  #  ),
  #  color = "black",
  #  alpha = 0.8
  #) +
  
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 15, face = "bold", margin = margin(r = -8)),
    axis.text.x = element_text(size = 13),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(size = 25, face = "bold"),
    plot.subtitle = element_text(size = 16)
  )

##### combined

combined <- first_challenge |>
  inner_join(run_out_inning, by = "challenge_team")

ggplot(combined,
       aes(y = reorder(challenge_team, avg_first_challenge_inning))) +
  geom_segment(aes(x = avg_first_challenge_inning,
                   xend = avg_run_out_inning,
                   yend = challenge_team),
               linewidth = 1) +
  geom_point(aes(x = avg_first_challenge_inning), size = 3) +
  geom_point(aes(x = avg_run_out_inning), size = 3, color = "red") +
  labs(
    title = "Challenge Timing: First Use vs Running Out",
    x = "Inning",
    y = "",
    subtitle = "Black = First Challenge | Red = Run Out"
  ) +
  theme_minimal()

ggplot(team_usage,
       aes(x = avg_challenges_per_game,
           y = avg_challenges_remaining)) +
  geom_point(size = 3) +
  geom_text(aes(label = challenge_team), nudge_y = 0.05, size = 3) +
  labs(
    title = "Challenge Usage vs Remaining",
    x = "Avg Challenges Used per Game",
    y = "Avg Challenges Remaining"
  ) +
  theme_minimal()


# Source - https://stackoverflow.com/a/69363164
# Posted by Harrison Jones
# Retrieved 2026-03-24, License - CC BY-SA 4.0


