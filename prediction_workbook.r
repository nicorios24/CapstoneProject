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
library(googlesheets4)

drive_auth()

# Connect to the existing Google Sheet
google_sheet_url <- "https://docs.google.com/spreadsheets/d/1WbW3JOmLmObQFNvD5UZjGLsSj_9ukIvRP6TUFWVBcu8/edit"

gs4_auth()

# Check that the Google Sheets batch-update endpoint is available
gs4_endpoints("sheets.spreadsheets.batchUpdate")

# Get worksheet information
sheet_info <- sheet_properties(google_sheet_url)

# Display worksheet names and IDs
print(sheet_info[, c("name", "id", "grid_rows", "grid_columns")])

# Check existing worksheet tabs
sheet_names(google_sheet_url)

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


# ==========================================
# GOOGLE SHEETS UPDATE AND FORMATTING
# ==========================================

google_sheet_url <- "https://docs.google.com/spreadsheets/d/1WbW3JOmLmObQFNvD5UZjGLsSj_9ukIvRP6TUFWVBcu8/edit"

google_sheet <- as_sheets_id(google_sheet_url)

# ------------------------------------------
# 1. GET EXISTING WORKSHEET INFORMATION
# ------------------------------------------

sheet_info <- sheet_properties(google_sheet)

player_sheet_id <- sheet_info$id[
  sheet_info$name == "Player Predictions"
]

team_sheet_id <- sheet_info$id[
  sheet_info$name == "Team Predictions"
]

# ------------------------------------------
# 2. PREPARE PLAYER POSITION SECTIONS
# ------------------------------------------

player_sections <- list()
player_layout <- list()

current_row <- 4

for (pos in c("QB", "RB", "WR", "TE")) {

  position_data <- player_predictions %>%
    filter(position == pos) %>%
    select(where(~ !all(is.na(.)))) %>%
    mutate(across(where(is.numeric), ~ round(.x, 2)))

  if (nrow(position_data) == 0) next

  heading_row <- current_row
  header_row <- current_row + 1
  data_start <- current_row + 2
  data_end <- current_row + 1 + nrow(position_data)

  player_sections[[pos]] <- position_data

  player_layout[[pos]] <- list(
    heading_row = heading_row,
    header_row = header_row,
    data_start = data_start,
    data_end = data_end,
    nrow = nrow(position_data),
    ncol = ncol(position_data)
  )

  current_row <- current_row + nrow(position_data) + 4
}

player_max_cols <- ncol(player_predictions)
team_max_cols <- ncol(team_predictions)

player_required_rows <- max(4, current_row - 1)
team_required_rows <- nrow(team_predictions) + 3

# Keep existing grid dimensions when larger.
player_grid_rows <- max(
  sheet_info$grid_rows[sheet_info$id == player_sheet_id],
  player_required_rows
)

player_grid_cols <- max(
  sheet_info$grid_columns[sheet_info$id == player_sheet_id],
  player_max_cols
)

team_grid_rows <- max(
  sheet_info$grid_rows[sheet_info$id == team_sheet_id],
  team_required_rows
)

team_grid_cols <- max(
  sheet_info$grid_columns[sheet_info$id == team_sheet_id],
  team_max_cols
)

# ------------------------------------------
# 3. GOOGLE SHEETS API HELPER
# ------------------------------------------

batch_update <- function(requests) {

  request <- googlesheets4::request_generate(
    endpoint = "sheets.spreadsheets.batchUpdate",
    params = list(
      spreadsheetId = "1WbW3JOmLmObQFNvD5UZjGLsSj_9ukIvRP6TUFWVBcu8",
      requests = requests
    )
  )

  response <- googlesheets4::request_make(request)

  if (httr::http_error(response)) {

    cat("Google Sheets API Error:\n")

    cat(
      httr::content(
        response,
        as = "text",
        encoding = "UTF-8"
      )
    )

    stop("Formatting request failed. See Google error above.")
  }

  cat("Google Sheets formatting applied successfully!\n")

  invisible(response)
}

# ------------------------------------------
# 4. PREPARE EXISTING WORKSHEETS
# ------------------------------------------

# Remove old merged cells so the new sections
# can be written in the correct locations.

initial_requests <- list(

  list(
    unmergeCells = list(
      range = list(
        sheetId = player_sheet_id,
        startRowIndex = 0,
        endRowIndex = player_grid_rows,
        startColumnIndex = 0,
        endColumnIndex = player_grid_cols
      )
    )
  ),

  list(
    unmergeCells = list(
      range = list(
        sheetId = team_sheet_id,
        startRowIndex = 0,
        endRowIndex = team_grid_rows,
        startColumnIndex = 0,
        endColumnIndex = team_grid_cols
      )
    )
  ),

  list(
    updateSheetProperties = list(
      properties = list(
        sheetId = player_sheet_id,
        gridProperties = list(
          rowCount = player_grid_rows,
          columnCount = player_grid_cols
        )
      ),
      fields = "gridProperties.rowCount,gridProperties.columnCount"
    )
  ),

  list(
    updateSheetProperties = list(
      properties = list(
        sheetId = team_sheet_id,
        gridProperties = list(
          rowCount = team_grid_rows,
          columnCount = team_grid_cols
        )
      ),
      fields = "gridProperties.rowCount,gridProperties.columnCount"
    )
  )
)

batch_update(initial_requests)

# ------------------------------------------
# 5. CLEAR OLD VALUES
# ------------------------------------------

# These operations clear cell contents, not formatting.

range_clear(
  google_sheet,
  range = paste0("A:", openxlsx::int2col(player_max_cols)),
  sheet = "Player Predictions"
)

range_clear(
  google_sheet,
  range = paste0("A:", openxlsx::int2col(team_max_cols)),
  sheet = "Team Predictions"
)

# ------------------------------------------
# 6. WRITE PLAYER PREDICTIONS
# ------------------------------------------

range_write(
  google_sheet,
  data = data.frame(
    value = "NFL 2026 PLAYER PREDICTIONS"
  ),
  range = "A1",
  sheet = "Player Predictions",
  col_names = FALSE,
  reformat = FALSE
)

range_write(
  google_sheet,
  data = data.frame(
    value = "Neural network projections by offensive position"
  ),
  range = "A2",
  sheet = "Player Predictions",
  col_names = FALSE,
  reformat = FALSE
)

for (pos in names(player_sections)) {

  layout <- player_layout[[pos]]

  # Position heading
  range_write(
    google_sheet,
    data = data.frame(
      value = paste(pos, "PREDICTIONS")
    ),
    range = paste0("A", layout$heading_row),
    sheet = "Player Predictions",
    col_names = FALSE,
    reformat = FALSE
  )

  # Position data and column headers
  range_write(
    google_sheet,
    data = player_sections[[pos]],
    range = paste0("A", layout$header_row),
    sheet = "Player Predictions",
    col_names = TRUE,
    reformat = FALSE
  )
}

# ------------------------------------------
# 7. WRITE TEAM PREDICTIONS
# ------------------------------------------

range_write(
  google_sheet,
  data = data.frame(
    value = "NFL 2026 TEAM PREDICTIONS"
  ),
  range = "A1",
  sheet = "Team Predictions",
  col_names = FALSE,
  reformat = FALSE
)

range_write(
  google_sheet,
  data = team_predictions,
  range = "A3",
  sheet = "Team Predictions",
  col_names = TRUE,
  reformat = FALSE
)

# ==========================================
# GOOGLE SHEETS FORMATTING
# ==========================================

# ------------------------------------------
# 8. COLOR HELPER
# ------------------------------------------

hex_rgb <- function(hex) {

  rgb_values <- grDevices::col2rgb(hex)[, 1] / 255

  list(
    red = unname(rgb_values[1]),
    green = unname(rgb_values[2]),
    blue = unname(rgb_values[3])
  )
}

# ------------------------------------------
# 9. FORMATTING REQUEST HELPERS
# ------------------------------------------

format_requests <- list()

add_request <- function(request) {

  format_requests[[length(format_requests) + 1]] <<- request
}

add_repeat_format <- function(
    sheet_id,
    start_row,
    end_row,
    start_col,
    end_col,
    format,
    fields = "userEnteredFormat"
) {

  add_request(
    list(
      repeatCell = list(
        range = list(
          sheetId = sheet_id,
          startRowIndex = start_row,
          endRowIndex = end_row,
          startColumnIndex = start_col,
          endColumnIndex = end_col
        ),
        cell = list(
          userEnteredFormat = format
        ),
        fields = fields
      )
    )
  )
}

add_row_height <- function(sheet_id, start_row, end_row, height) {

  add_request(
    list(
      updateDimensionProperties = list(
        range = list(
          sheetId = sheet_id,
          dimension = "ROWS",
          startIndex = start_row,
          endIndex = end_row
        ),
        properties = list(
          pixelSize = height
        ),
        fields = "pixelSize"
      )
    )
  )
}

add_column_width <- function(sheet_id, columns, width) {

  add_request(
    list(
      updateDimensionProperties = list(
        range = list(
          sheetId = sheet_id,
          dimension = "COLUMNS",
          startIndex = 0,
          endIndex = columns
        ),
        properties = list(
          pixelSize = width
        ),
        fields = "pixelSize"
      )
    )
  )
}

add_merge <- function(sheet_id, row, columns) {

  if (columns > 1) {

    add_request(
      list(
        mergeCells = list(
          range = list(
            sheetId = sheet_id,
            startRowIndex = row - 1,
            endRowIndex = row,
            startColumnIndex = 0,
            endColumnIndex = columns
          ),
          mergeType = "MERGE_ALL"
        )
      )
    )
  }
}

# ------------------------------------------
# 10. BASE FORMATTING
# ------------------------------------------

# Reset cell formatting on the two prediction
# worksheets before applying the new design.

base_format <- list(
  backgroundColor = hex_rgb("#FFFFFF"),
  textFormat = list(
    foregroundColor = hex_rgb("#222222"),
    fontSize = 10
  ),
  verticalAlignment = "MIDDLE",
  wrapStrategy = "OVERFLOW_CELL"
)

add_repeat_format(
  player_sheet_id,
  0,
  player_grid_rows,
  0,
  player_grid_cols,
  base_format
)

add_repeat_format(
  team_sheet_id,
  0,
  team_grid_rows,
  0,
  team_grid_cols,
  base_format
)

# ------------------------------------------
# 11. MAIN TITLE FORMATTING
# ------------------------------------------

title_format <- list(
  backgroundColor = hex_rgb("#17365D"),
  textFormat = list(
    foregroundColor = hex_rgb("#FFFFFF"),
    bold = TRUE,
    fontSize = 18
  ),
  horizontalAlignment = "CENTER",
  verticalAlignment = "MIDDLE"
)

subtitle_format <- list(
  textFormat = list(
    foregroundColor = hex_rgb("#666666"),
    fontSize = 10
  ),
  verticalAlignment = "MIDDLE"
)

# Player title and subtitle
add_merge(player_sheet_id, 1, player_max_cols)
add_merge(player_sheet_id, 2, player_max_cols)

add_repeat_format(
  player_sheet_id,
  0, 1,
  0, player_max_cols,
  title_format
)

add_repeat_format(
  player_sheet_id,
  1, 2,
  0, player_max_cols,
  subtitle_format
)

add_row_height(player_sheet_id, 0, 1, 32)

# Team title
add_merge(team_sheet_id, 1, team_max_cols)

add_repeat_format(
  team_sheet_id,
  0, 1,
  0, team_max_cols,
  title_format
)

add_row_height(team_sheet_id, 0, 1, 32)

# ------------------------------------------
# 12. POSITION SECTION FORMATTING
# ------------------------------------------

position_colors <- list(
  QB = "#4472C4",
  RB = "#548235",
  WR = "#C65911",
  TE = "#7030A0"
)

for (pos in names(player_sections)) {

  layout <- player_layout[[pos]]

  # Position section heading
  section_format <- list(
    backgroundColor = hex_rgb(position_colors[[pos]]),
    textFormat = list(
      foregroundColor = hex_rgb("#FFFFFF"),
      bold = TRUE,
      fontSize = 12
    ),
    verticalAlignment = "MIDDLE"
  )

  add_merge(
    player_sheet_id,
    layout$heading_row,
    layout$ncol
  )

  add_repeat_format(
    player_sheet_id,
    layout$heading_row - 1,
    layout$heading_row,
    0,
    layout$ncol,
    section_format
  )

  add_row_height(
    player_sheet_id,
    layout$heading_row - 1,
    layout$heading_row,
    24
  )

  # Column header formatting
  header_format <- list(
    backgroundColor = hex_rgb("#4472C4"),
    textFormat = list(
      foregroundColor = hex_rgb("#FFFFFF"),
      bold = TRUE,
      fontSize = 10
    ),
    horizontalAlignment = "CENTER",
    verticalAlignment = "MIDDLE",
    wrapStrategy = "WRAP"
  )

  add_repeat_format(
    player_sheet_id,
    layout$header_row - 1,
    layout$header_row,
    0,
    layout$ncol,
    header_format
  )

  add_row_height(
    player_sheet_id,
    layout$header_row - 1,
    layout$header_row,
    32
  )

  # Numeric formatting
  numeric_columns <- which(
    vapply(player_sections[[pos]], is.numeric, logical(1))
  )

  if (length(numeric_columns) > 0) {

    add_repeat_format(
      player_sheet_id,
      layout$data_start - 1,
      layout$data_end,
      min(numeric_columns) - 1,
      max(numeric_columns),
      list(
        numberFormat = list(
          type = "NUMBER",
          pattern = "0.00"
        )
      ),
      fields = "userEnteredFormat.numberFormat"
    )

    # Apply number formatting only to actual numeric columns.
    if (length(numeric_columns) > 1) {

      for (column in numeric_columns) {

        add_repeat_format(
          player_sheet_id,
          layout$data_start - 1,
          layout$data_end,
          column - 1,
          column,
          list(
            numberFormat = list(
              type = "NUMBER",
              pattern = "0.00"
            )
          ),
          fields = "userEnteredFormat.numberFormat"
        )
      }
    }
  }

  # Alternate row shading
  if (layout$nrow >= 2) {

    for (row in seq(
      layout$data_start + 1,
      layout$data_end,
      by = 2
    )) {

      add_repeat_format(
        player_sheet_id,
        row - 1,
        row,
        0,
        layout$ncol,
        list(
          backgroundColor = hex_rgb("#EAF0F8")
        ),
        fields = "userEnteredFormat.backgroundColor"
      )
    }
  }

  # Surrounding table borders
  add_request(
    list(
      updateBorders = list(
        range = list(
          sheetId = player_sheet_id,
          startRowIndex = layout$header_row - 1,
          endRowIndex = layout$data_end,
          startColumnIndex = 0,
          endColumnIndex = layout$ncol
        ),
        top = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        bottom = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        left = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        right = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        )
      )
    )
  )

  # Dark navy header bottom border
  add_request(
    list(
      updateBorders = list(
        range = list(
          sheetId = player_sheet_id,
          startRowIndex = layout$header_row - 1,
          endRowIndex = layout$header_row,
          startColumnIndex = 0,
          endColumnIndex = layout$ncol
        ),
        bottom = list(
          style = "SOLID_MEDIUM",
          color = hex_rgb("#17365D")
        )
      )
    )
  )
}

# ------------------------------------------
# 13. TEAM HEADER FORMATTING
# ------------------------------------------

team_header_format <- list(
  backgroundColor = hex_rgb("#17365D"),
  textFormat = list(
    foregroundColor = hex_rgb("#FFFFFF"),
    bold = TRUE,
    fontSize = 11
  ),
  horizontalAlignment = "CENTER",
  verticalAlignment = "MIDDLE",
  wrapStrategy = "WRAP"
)

add_repeat_format(
  team_sheet_id,
  2, 3,
  0, team_max_cols,
  team_header_format
)

add_row_height(team_sheet_id, 2, 3, 30)

# Team table borders
if (nrow(team_predictions) > 0) {

  add_request(
    list(
      updateBorders = list(
        range = list(
          sheetId = team_sheet_id,
          startRowIndex = 2,
          endRowIndex = team_required_rows,
          startColumnIndex = 0,
          endColumnIndex = team_max_cols
        ),
        top = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        bottom = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        left = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        ),
        right = list(
          style = "SOLID",
          color = hex_rgb("#D9E2F3")
        )
      )
    )
  )
}

# ------------------------------------------
# 14. COLUMN WIDTHS
# ------------------------------------------

add_column_width(
  player_sheet_id,
  player_max_cols,
  120
)

add_column_width(
  team_sheet_id,
  team_max_cols,
  135
)

# ------------------------------------------
# 15. FREEZE ROWS
# ------------------------------------------

add_request(
  list(
    updateSheetProperties = list(
      properties = list(
        sheetId = player_sheet_id,
        gridProperties = list(
          frozenRowCount = 3
        )
      ),
      fields = "gridProperties.frozenRowCount"
    )
  )
)

add_request(
  list(
    updateSheetProperties = list(
      properties = list(
        sheetId = team_sheet_id,
        gridProperties = list(
          frozenRowCount = 3
        )
      ),
      fields = "gridProperties.frozenRowCount"
    )
  )
)

# ------------------------------------------
# 16. TEAM FILTER
# ------------------------------------------

if (nrow(team_predictions) > 0) {

  add_request(
    list(
      setBasicFilter = list(
        filter = list(
          range = list(
            sheetId = team_sheet_id,
            startRowIndex = 2,
            endRowIndex = team_required_rows,
            startColumnIndex = 0,
            endColumnIndex = team_max_cols
          )
        )
      )
    )
  )
}

# ------------------------------------------
# 17. APPLY ALL FORMATTING
# ------------------------------------------

batch_update(format_requests)

# ------------------------------------------
# 18. CONFIRM UPDATE
# ------------------------------------------

cat(
  "\nGoogle Sheet successfully updated!\n",
  "Player sections: QB, RB, WR, TE\n",
  "Player rows: ", player_required_rows, "\n",
  "Team rows: ", team_required_rows, "\n",
  "Existing spreadsheet link: ", google_sheet_url, "\n"
)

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