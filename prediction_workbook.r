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
library(openxlsx)
library(googledrive)

drive_auth()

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

# Organize player predictions
player_predictions <- all_player_predictions %>%
  filter(position %in% c("QB", "RB", "WR", "TE")) %>%
  select(-any_of("headshot_url")) %>%
  arrange(position, week, player_display_name)

# Organize team predictions
team_predictions <- team_data %>%
  arrange(week) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Create the formatted Excel workbook
wb <- createWorkbook()

# Create worksheets
addWorksheet(wb, "Player Predictions", gridLines = FALSE)
addWorksheet(wb, "Team Predictions", gridLines = FALSE)

# Styles
title_style <- createStyle(
  fontSize = 18,
  textDecoration = "bold",
  fontColour = "white",
  fgFill = "#17365D",
  halign = "center",
  valign = "center"
)

subtitle_style <- createStyle(
  fontSize = 10,
  fontColour = "#666666"
)

header_style <- createStyle(
  fontSize = 10,
  textDecoration = "bold",
  fontColour = "white",
  fgFill = "#4472C4",
  halign = "center",
  valign = "center",
  border = "Bottom",
  borderColour = "#17365D",
  wrapText = TRUE
)

number_style <- createStyle(
  numFmt = "0.00"
)

team_header_style <- createStyle(
  fontSize = 11,
  textDecoration = "bold",
  fontColour = "white",
  fgFill = "#17365D",
  halign = "center",
  valign = "center",
  wrapText = TRUE
)

position_styles <- list(
  QB = createStyle(
    fontSize = 12,
    textDecoration = "bold",
    fontColour = "white",
    fgFill = "#4472C4"
  ),
  RB = createStyle(
    fontSize = 12,
    textDecoration = "bold",
    fontColour = "white",
    fgFill = "#548235"
  ),
  WR = createStyle(
    fontSize = 12,
    textDecoration = "bold",
    fontColour = "white",
    fgFill = "#C65911"
  ),
  TE = createStyle(
    fontSize = 12,
    textDecoration = "bold",
    fontColour = "#FFFFFF",
    fgFill = "#7030A0"
  )
)

# PLAYER PREDICTIONS SHEET

player_sheet <- "Player Predictions"

max_cols <- ncol(player_predictions)

# Main title
writeData(
  wb,
  player_sheet,
  "NFL 2026 PLAYER PREDICTIONS",
  startRow = 1,
  startCol = 1
)

mergeCells(wb, player_sheet, cols = 1:max_cols, rows = 1)

addStyle(
  wb,
  player_sheet,
  title_style,
  rows = 1,
  cols = 1:max_cols,
  gridExpand = TRUE
)

setRowHeights(wb, player_sheet, rows = 1, heights = 32)

writeData(
  wb,
  player_sheet,
  "Neural network projections by offensive position",
  startRow = 2,
  startCol = 1
)

mergeCells(wb, player_sheet, cols = 1:max_cols, rows = 2)

addStyle(
  wb,
  player_sheet,
  subtitle_style,
  rows = 2,
  cols = 1
)

# Write each position as its own section
current_row <- 4

for (pos in c("QB", "RB", "WR", "TE")) {

  position_data <- player_predictions %>%
    filter(position == pos) %>%
    select(where(~ !all(is.na(.)))) %>%
    mutate(across(where(is.numeric), ~ round(.x, 2)))

  if (nrow(position_data) == 0) next

  section_cols <- ncol(position_data)

  # Position heading
  writeData(
    wb,
    player_sheet,
    paste(pos, "PREDICTIONS"),
    startRow = current_row,
    startCol = 1
  )

  mergeCells(
    wb,
    player_sheet,
    cols = 1:section_cols,
    rows = current_row
  )

  addStyle(
    wb,
    player_sheet,
    position_styles[[pos]],
    rows = current_row,
    cols = 1:section_cols,
    gridExpand = TRUE
  )

  setRowHeights(
    wb,
    player_sheet,
    rows = current_row,
    heights = 24
  )

  current_row <- current_row + 1

  # Column headings and prediction data
  writeData(
    wb,
    player_sheet,
    position_data,
    startRow = current_row,
    startCol = 1,
    headerStyle = header_style,
    borders = "surrounding"
  )

  addStyle(
  wb,
  player_sheet,
  number_style,
  rows = (current_row + 1):(current_row + nrow(position_data)),
  cols = which(sapply(position_data, is.numeric)),
  gridExpand = TRUE,
  stack = TRUE
)

  addStyle(
    wb,
    player_sheet,
    header_style,
    rows = current_row,
    cols = 1:section_cols,
    gridExpand = TRUE
  )

  setRowHeights(
    wb,
    player_sheet,
    rows = current_row,
    heights = 32
  )

  # Alternate row shading
  if (nrow(position_data) > 0) {
    alternate_style <- createStyle(
      fgFill = "#EAF0F8"
    )

    data_rows <- (current_row + 1):(current_row + nrow(position_data))

    addStyle(
      wb,
      player_sheet,
      alternate_style,
      rows = data_rows[seq_along(data_rows) %% 2 == 0],
      cols = 1:section_cols,
      gridExpand = TRUE,
      stack = TRUE
    )
  }

  current_row <- current_row + nrow(position_data) + 3
}

# Column widths and frozen title area
setColWidths(
  wb,
  player_sheet,
  cols = 1:max_cols,
  widths = 16
)

freezePane(
  wb,
  player_sheet,
  firstActiveRow = 4,
  firstActiveCol = 1
)

# TEAM PREDICTIONS SHEET

writeData(
  wb,
  "Team Predictions",
  "NFL 2026 TEAM PREDICTIONS",
  startRow = 1,
  startCol = 1
)

mergeCells(
  wb,
  "Team Predictions",
  cols = 1:ncol(team_predictions),
  rows = 1
)

addStyle(
  wb,
  "Team Predictions",
  title_style,
  rows = 1,
  cols = 1:ncol(team_predictions),
  gridExpand = TRUE
)

writeData(
  wb,
  "Team Predictions",
  team_predictions,
  startRow = 3,
  startCol = 1,
  headerStyle = team_header_style,
  borders = "surrounding",
  withFilter = TRUE
)

setColWidths(
  wb,
  "Team Predictions",
  cols = 1:ncol(team_predictions),
  widths = 18
)

setRowHeights(
  wb,
  "Team Predictions",
  rows = 3,
  heights = 30
)

freezePane(
  wb,
  "Team Predictions",
  firstActiveRow = 4
)

# Save the Excel workbook locally
saveWorkbook(
  wb,
  "NFL_2026_Predictions.xlsx",
  overwrite = TRUE
)

# Upload and convert the workbook into Google Sheets
google_sheet <- drive_upload(
  media = "NFL_2026_Predictions.xlsx",
  name = "NFL 2026 Predictions",
  type = "spreadsheet"
)

# Allow anyone with the link to view the spreadsheet
drive_share(
  google_sheet,
  role = "reader",
  type = "anyone"
)

# Generate the Google Sheets link
google_sheet_url <- paste0(
  "https://docs.google.com/spreadsheets/d/",
  google_sheet$id[1],
  "/edit"
)

# Display the link
cat("Google Sheets link:\n", google_sheet_url)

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

player_predictions <- all_player_predictions %>%
  select(-any_of("headshot_url"))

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