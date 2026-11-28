# Load libraries
library(tidyverse)
library(nflreadr)
library(torch)
library(luz)
library(ggplot2)
library(nflplotR)
library(slider)
library(recipes)
library(yardstick)
library(writexl)
library(nflreadr)
library(tidyverse)
library(readxl)

list.files(pattern = "\\.csv$", ignore.case = TRUE)

# Import RB predictions
rb_data <- read.csv("rb_2026_predictions.csv")

# Import WR predictions
wr_data <- read.csv("WR_2026_Neural_Network_Predictions.csv")

# Import TE predictions
te_data <- read.csv("TE_2026_Neural_Network_Predictions.csv")

# Import QB predictions
qb_data <- read.csv("QB_2026_Neural_Network_Predictions.csv")

# Import team predictions
team_data <- read.csv("season_predict_clean.csv")

# Check the imported data
dim(rb_data)
dim(wr_data)
dim(te_data)
dim(qb_data)
dim(team_data)

# Check column names
names(rb_data)
names(wr_data)
names(te_data)
names(qb_data)
names(team_data)

rb_data <- rb_data |>
  dplyr::rename(
    player_display_name = player,
    opponent_team = opponent
  )

te_data <- te_data |>
  dplyr::rename(
    actual_targets = targets,
    actual_receptions = receptions,
    actual_receiving_yards = receiving_yards,
    actual_receiving_tds = receiving_tds
  )

wr_data <- wr_data |>
  dplyr::rename(
    predicted_receiving_yards = predicted_yards,
    predicted_td_probability = td_probability
  )

names(qb_data) <- tolower(names(qb_data))

names(rb_data)
names(wr_data)
names(te_data)
names(qb_data)

all_player_predictions <- bind_rows(
  QB = qb_data,
  RB = rb_data,
  WR = wr_data,
  TE = te_data,
  .id = "position"
)

dim(all_player_predictions)

table(all_player_predictions$position)

all_player_predictions %>%
  count(week, position)

player_predictions <- all_player_predictions %>%
  arrange(week, position, player_display_name)

team_predictions <- team_data %>%
  arrange(week)

write_xlsx(
  list(
    "Player Predictions" = player_predictions,
    "Team Predictions" = team_predictions
  ),
  "NFL_2026_Predictions.xlsx"
)

file.exists("NFL_2026_Predictions.xlsx")

names(qb_data)
names(rb_data)
names(wr_data)
names(te_data)

player_info <- load_players() %>%
  select(
    player_id = gsis_id,
    player_display_name = display_name,
    headshot_url = headshot
  ) %>%
  distinct()

names(player_info)

head(player_info)

player_info %>%
  count(player_display_name) %>%
  filter(n > 1)

# Load the player prediction results
player_predictions <- read_excel(
  "NFL_2026_Predictions.xlsx",
  sheet = "Player Predictions"
)

# Combine the actual and predicted yardage
# for each position into one dataset

actual_predicted_data <- bind_rows(

  # Quarterbacks
  player_predictions |>
    filter(position == "QB") |>
    transmute(
      position = "QB",
      actual = actual_passing_yards,
      predicted = predicted_passing_yards
    ),

  # Running backs
  player_predictions |>
    filter(position == "RB") |>
    transmute(
      position = "RB",
      actual = actual_rushing_yards,
      predicted = predicted_rushing_yards
    ),

  # Wide receivers
  player_predictions |>
    filter(position == "WR") |>
    transmute(
      position = "WR",
      actual = actual_receiving_yards,
      predicted = predicted_receiving_yards
    ),

  # Tight ends
  player_predictions |>
    filter(position == "TE") |>
    transmute(
      position = "TE",
      actual = actual_receiving_yards,
      predicted = predicted_receiving_yards
    )
) |>
  filter(
    !is.na(actual),
    !is.na(predicted)
  )

# Calculate MAE and RMSE for each position
position_metrics <- actual_predicted_data |>
  group_by(position) |>
  summarise(
    sample_size = n(),
    MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    .groups = "drop"
  )

# Display the metrics
position_metrics

# Create the actual vs. predicted plot
actual_vs_predicted_plot <- ggplot(
  actual_predicted_data,
  aes(x = actual, y = predicted)
) +

  # Individual player predictions
  geom_point(
    alpha = 0.35,
    size = 1.5
  ) +

  # Perfect prediction reference line
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    linewidth = 0.8
  ) +

  # Separate panel for each position
  facet_wrap(
    ~ position,
    scales = "free"
  ) +

  # Display MAE, RMSE, and sample size
  geom_text(
    data = position_metrics,
    aes(
      x = -Inf,
      y = Inf,
      label = sprintf(
        "MAE: %.1f\nRMSE: %.1f\nN: %d",
        MAE,
        RMSE,
        sample_size
      )
    ),
    inherit.aes = FALSE,
    hjust = -0.1,
    vjust = 1.2,
    size = 3.5
  ) +

  labs(
    title = "Actual vs. Predicted NFL Player Statistics",
    subtitle = "Comparison of model predictions across four position groups",
    x = "Actual Yards",
    y = "Predicted Yards"
  ) +

  theme_minimal(base_size = 14) +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 17
    ),
    plot.subtitle = element_text(size = 11),
    strip.text = element_text(
      face = "bold",
      size = 13
    ),
    panel.spacing = unit(1.5, "lines")
  )

# Display the plot
actual_vs_predicted_plot

# Save a high-resolution image for the poster
ggsave(
  "Actual_vs_Predicted_by_Position.png",
  plot = actual_vs_predicted_plot,
  width = 12,
  height = 9,
  dpi = 300
)