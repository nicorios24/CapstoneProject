# NFL Analytics & Machine Learning Capstone

An NFL analytics project using machine learning and neural networks to predict NFL game outcomes and individual player performance.

## Project Overview

This project develops a machine learning-based NFL analytics platform using historical NFL statistics and performance data. The goal is to explore how machine learning can be applied to professional football to predict team outcomes and individual player performance.

The project includes two main components:

1. **Game Outcome Predictions:** A neural network model that predicts NFL game outcomes using team-level performance statistics.
2. **Player Performance Predictions:** Separate machine learning models that predict individual player statistics for quarterbacks (QB), running backs (RB), wide receivers (WR), and tight ends (TE).

The project also incorporates upcoming game predictions, allowing the models to generate projections for players and teams before games are played.

## Models & Methodology

The project uses neural networks implemented in R with the `torch` and `luz` packages.

### 1. NFL Game Outcome Model

The game prediction model uses historical NFL play-by-play and schedule data to estimate the probability of a team winning a game.

Features include:

- EPA per play
- Success rate
- Yards per play
- Turnovers

The model uses historical NFL data to identify team performance patterns and generate win probabilities.

### 2. NFL Player Performance Models

Separate neural network models are developed for four offensive positions:

- **Quarterbacks (QB)**
- **Running Backs (RB)**
- **Wide Receivers (WR)**
- **Tight Ends (TE)**

The models use historical player statistics, recent performance trends, and opponent-related information to predict individual player performance.

Features include:

- Previous game statistics
- Rolling averages over the last 3 and 5 games
- Previous season performance
- Historical performance against opponents
- Opponent defensive statistics

The running back model also incorporates game environment information, including weather conditions and stadium characteristics.

### 3. Upcoming Game Predictions

The project generates predictions for upcoming NFL games in addition to analyzing completed games.

Predictions include projected player statistics and team win probabilities. Upcoming games are included in the prediction output alongside historical results, allowing predicted and actual performance to be compared.

## Data

NFL data is obtained primarily through the `nflreadr` package in R.

The project uses historical NFL data from 2020 through 2026, depending on the model and prediction task.

Data includes:

- NFL play-by-play statistics
- Game schedules and results
- Team performance statistics
- Individual player statistics
- Opponent defensive performance

## Technologies & Requirements

The project is developed using R and the following packages and tools:

- R
- torch
- luz
- tidyverse
- nflreadr
- ggplot2
- nflplotR
- slider
- recipes
- yardstick
- readxl
- writexl
- openxlsx

Additional data sources and tools:

- NFLverse data
- Google Sheets

## Project Outputs

The project generates several outputs for analyzing NFL predictions:

- Team win probability predictions
- Player performance projections by position
- Upcoming game predictions
- Actual vs. predicted performance comparisons
- Model evaluation metrics
- Data visualizations and performance charts
- Organized prediction spreadsheets

Prediction results are also made available through a Google Sheets spreadsheet for easier access and viewing.

## Model Evaluation

Model performance is evaluated using appropriate metrics depending on the prediction task.

**Game outcome model:**
- Accuracy
- Brier Score
- Log Loss

**Player performance models:**
- Mean Absolute Error (MAE)
- Root Mean Squared Error (RMSE)

The models are evaluated against baseline predictions to measure whether machine learning improves predictive performance.

## Reproducing the Project

1. Clone this repository.
2. Open the project in RStudio or Positron.
3. Install the required R packages.
4. Ensure the necessary NFL data and API connections are available.
5. Run the R scripts in the project directory to train the models and generate predictions.
6. Review the generated prediction files and visualizations.

Some scripts may require an internet connection to retrieve NFL and weather data.

## Project Goals

The overall goal of this capstone is to demonstrate how machine learning and historical sports data can be used to analyze professional football and generate predictions.

The project explores the application of neural networks to both team-level and individual player-level performance, while evaluating model accuracy and identifying opportunities for future improvements.
