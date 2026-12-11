# Football Player Roles and Position Prediction

Our project analyzes stats from players in the Premier League, LaLiga, and Bundesliga using R. 
The goal is to see if the playing styles given by the data match traditional football positions ("DF", "MF", "FW").

## Project Goals
1. **PCA:** Find the most important variables and reduce dimensionality given the big size of the dataset (220 variables).
2. **Clustering:** Group players by position and determine playing styles using K-Means and hierarchical clustering, and compare both methods.
3. **Classification:** Train a decision tree to predict a player's position from their stats.

## Project Structure
* `data.csv` — Raw dataset containing player statistics from FBref, SofaScore, and Understat.
* `ScriptDelivery.R` — Main R script with data cleaning, PCA, clustering, and decision tree classification.
* `Delivery_PDF.pdf` — Written report explaining the steps followed and results obtained in detail.
* `README.md` — Project summary and instructions to run the code.

## Required Libraries
This project requires the following packages from R:
* `tidyverse` — Data cleaning, transformations, and `ggplot2` charts.
* `factoextra` — PCA, scree, and cluster visualizations.
* `cluster` & `mclust` — Silhouette scores and Adjusted Rand Index (ARI) comparisons.
* `rpart` & `rpart.plot` — Building, pruning, and plotting the decision tree.
* `caret` — Stratified train/test splitting and confusion matrix evaluation.

## How to Run
1. Open R or RStudio and install the required packages (only needed the first time):
   ```r
   install.packages(c("tidyverse", "factoextra", "rpart", "rpart.plot", "cluster", "mclust", "caret"))