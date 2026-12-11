# Football Player Roles and Position Prediction

Our project analyzes real life stats from players in the Premier League, LaLiga, and Bundesliga using R.
The goal is to see if the playing styles given by the data match traditional football positions ("DF", "MF", FW").

## Project Goals
1. **PCA:** Find the most important variables and make a dimensionality reduction given the big size of the dataset (220 variables).
2. **Clustering:** Group players by position and determine playing style using K-Means and hierarchical clustering,
  and compare both methods.
3. **Classification:** Train a decision tree to predict a players position from their stats.

## Data Cleaning
Starting from "data.csv" (FBref, SofaScore, and Understat stats):
 1. Removed goalkeepers ("GK") and FIFA video game stats.
 2. Merged players who played for more than one club using averages by minutes played.
 2. Kept players with at least **900 minutes**.
 3. Removed duplicate player names, leaving **859 players** (324 DF, 411 MF, 124 FW).
 4. Converted totals into per-90-minute rates ("_p90") and removed redundant stats, keeping just **23 variables**.

## Main Results

### 1. PCA
* The first **8 components explain 80.96%** of the variance.
* **PC1 (30.7%)** separates defensive actions (clearances, aerial duels) from attacking actions (expected goals, expected assists).
* **PC2 (18.5%)** measures involvement with the ball (touches, final-third passes, ball recoveries).

### 2. Overall Clustering (K-Means, k = 3)
Players naturally split into three styles:
* **Finishers (182):** Mostly forwards (111 FW, 70 MF, 1 DF) with high expected goals.
* **Creators (242):** Mostly midfielders (204 MF, 26 DF, 12 FW) with high expected assists and final-third passes.
* **Defenders (435):** Mostly defenders (297 DF, 137 MF, 1 FW) with high clearances and aerial duels.
* Defenders and forwards stay in clear groups, while midfielders split across all three styles.

### 3. Clustering by Position (K-Means vs Hierarchical, k = 2)
Both methods agree on two main roles inside each position:
* **Forwards (124):** Box strikers (88) vs creative/wide forwards (36) — **89.5% agree**.
* **Midfielders (411):** Holding/playmakers (212) vs attacking midfielders/wingers (199) — **92.2% agree**.
* **Defenders (324):** Classic centre-backs (201) vs attacking full-backs (123) — **90.4% agree**.
* Removing the Bundesliga gives almost the exact same groups.

### 4. Position Prediction (Decision Tree)
Trained on 70% of the data and tested on the remaining 30% (257 players):
* **Test Accuracy:** **84.05%** (compared to 47.86% if always guessing MF which is the noramlest case).
* **Most important stats:** Clearances, possession won in the attacking third, and ball recoveries.
* **Errors:** Almost all mistakes (40 out of 41) involve midfielders being confused with defenders or forwards, 
  confirming their part taking in the other 2 roles.

## How to Run

Install the required R packages and run the code:
```r
install.packages(c("tidyverse", "factoextra", "rpart", "rpart.plot", "cluster", "mclust", "caret"))