####SETUP

library(tidyverse)
library(factoextra)
library(rpart)
library(cluster)
library(mclust)
library(rpart.plot)
library(caret)

set.seed(123)

####DATA AND VARIABLE SELECTION
data <- read.csv("data.csv")
colnames(data)
filtered_data = data %>%
  filter(league %in% c("GER-Bundesliga", "ESP-La Liga", "ENG-Premier League")) %>% 
  select(-contains("fifa")) %>%
  select(player, born, multi_club, team, league, pos, age,
         playing_time_min, playing_time_mp,
         fb_gls, fb_ast, fb_sot_pct, fb_g_sh,
         np_xg_p90, xa_p90, xg_chain_p90, shots_p90,
         key_passes_p90, np_g_minus_xg,
         ss_bigChancesCreated, ss_bigChancesMissed, us_xg_buildup,
         ss_accuratePassesPercentage, ss_accurateOppositionHalfPasses,
         ss_accurateFinalThirdPasses, ss_accurateLongBallsPercentage,
         ss_accurateCrossesPercentage,
         ss_successfulDribbles, ss_successfulDribblesPercentage,
         ss_groundDuelsWonPercentage, ss_aerialDuelsWonPercentage,
         ss_totalDuelsWonPercentage,
         interceptions_p90, tackles_won_p90, ss_tacklesWonPercentage,
         ss_clearances, ss_blockedShots, ss_ballRecovery, ss_dribbledPast,
         ss_possessionWonAttThird, ss_possessionLost, ss_touches,
         ss_wasFouled, fouls_p90, ss_minutesPlayed, us_minutes
  ) %>%
  filter(pos != "GK")

nrow(filtered_data)
funnel <- c(initial_rows = nrow(filtered_data))   # players kept after each cleaning step (for the report)
#Filter just 3 out of top 5 leagues, so that we can reduce amount of instances.
#these give us enough variation in players and styles, and we have a dataset with a manageable size.
#We select the variables related to the actual identification and performance in real life, and 
#take away the variables related to the FIFA video game, considering that they do not contribute to our analysis.
#We also drop goalkeepers, considering that their relevant stats are not comparable to 
#those for outfield players.

#Similarly, we do not want data or insights to be altered by players with low or no contribution to its team. 
#Therefore, we remove those who have less than 900 minutes played during the season.

####RENAMING VARIABLES AND STANDARDIZING (PER-90)

#Remove the source prefixes (fb for FBref, ss for SofaScore, us for Understat)

cleaned_data <- filtered_data %>%
  rename_with(~ str_remove(.x, "^(fb|ss|us)_"))   

cleaned_data <- cleaned_data %>%
  mutate(
    gls_p90 = gls / playing_time_min * 90,
    ast_p90 = ast / playing_time_min * 90,
    bigChancesCreated_p90 = bigChancesCreated / minutesPlayed * 90,
    bigChancesMissed_p90 = bigChancesMissed / minutesPlayed * 90,
    accurateOppositionHalfPasses_p90 = accurateOppositionHalfPasses / minutesPlayed * 90,
    accurateFinalThirdPasses_p90 = accurateFinalThirdPasses / minutesPlayed * 90,
    successfulDribbles_p90 = successfulDribbles / minutesPlayed * 90,
    clearances_p90 = clearances / minutesPlayed * 90,
    blockedShots_p90 = blockedShots / minutesPlayed * 90,
    ballRecovery_p90 = ballRecovery / minutesPlayed * 90,
    dribbledPast_p90 = dribbledPast / minutesPlayed * 90,
    possessionWonAttThird_p90 = possessionWonAttThird / minutesPlayed * 90,
    possessionLost_p90 = possessionLost / minutesPlayed * 90,
    touches_p90 = touches / minutesPlayed * 90,
    wasFouled_p90 = wasFouled / minutesPlayed * 90,
    xg_buildup_p90 = xg_buildup / minutes * 90,
    np_g_minus_xg_p90 = np_g_minus_xg / minutes * 90
  )
#sofascore-based stats are divided by the minute count of sofascore (minutesplayed), fbref-based ones by the 
#fbref minute count (playing_time_min), and understat-based ones by the understat minute count (minutes).


cleaned_data <- cleaned_data %>%
  select(-gls, -ast, -bigChancesCreated, -bigChancesMissed,
         -accurateOppositionHalfPasses, -accurateFinalThirdPasses,
         -successfulDribbles, -clearances, -blockedShots,
         -ballRecovery, -dribbledPast, -possessionWonAttThird,
         -possessionLost, -touches, -wasFouled,
         -xg_buildup, -np_g_minus_xg, -minutes)

# Here we convert cumulative statistics (which takes the aggregate, and not proportional values)
# into per 90 minute values, so that the performances can be compared without having to take into account 
# the minutes played. Hence, after creating the per90 variables, we take away the original ones (avoid redundancy)


performance_vars <- c(
  "sot_pct", "g_sh", "np_xg_p90", "xa_p90", "xg_chain_p90",
  "shots_p90", "key_passes_p90", "np_g_minus_xg_p90", "xg_buildup_p90",
  "accuratePassesPercentage", "accurateLongBallsPercentage",
  "accurateCrossesPercentage", "successfulDribblesPercentage",
  "groundDuelsWonPercentage", "aerialDuelsWonPercentage",
  "totalDuelsWonPercentage", "interceptions_p90",
  "tackles_won_p90", "tacklesWonPercentage", "fouls_p90",
  "gls_p90", "ast_p90", "bigChancesCreated_p90",
  "bigChancesMissed_p90", "accurateOppositionHalfPasses_p90",
  "accurateFinalThirdPasses_p90", "successfulDribbles_p90",
  "clearances_p90", "blockedShots_p90", "ballRecovery_p90",
  "dribbledPast_p90", "possessionWonAttThird_p90",
  "possessionLost_p90", "touches_p90", "wasFouled_p90"
)

#These ones above are all the performance variables available after cleaning. 
#They will later be used for PCA, clustering...

# Dividing by zero (or the source itself) can leave Inf/NaN values (e.g. one
# player has an infinite tackles_won_p90). We turn them into NA, which will be handled
# later on with the rest of missing values.

#(at first, we had a case of a variable which got to infinite, and we had 
#to manually correct that error. putting this command here makes us prevent it).
cleaned_data <- cleaned_data %>%
  mutate(across(all_of(performance_vars), ~ if_else(is.finite(.x), .x, NA_real_)))


#### MERGE PLAYERS WITH SEVERAL CLUBS
#The dataset has a row for each player-club instance, so a player who changed club during the season 
#appears in two rows (f.ex. Antoine Semenyo, playing for Manchester City and Bournemouth).
#Merged into one row per player.
#  - per-90 and percentage stats: average weighted by minutes at each club
#     (1000 min in club A and 2000 in club B means club B weighs double)
#   - minutes and matches: summed
#   - teams and leagues: both are kept


cleaned_data <- cleaned_data %>%
  mutate(original_min = playing_time_min) %>%
  group_by(player, born) %>%
  summarise(
    team = paste(unique(team), collapse = ", "),
    league = paste(unique(league), collapse = ", "),
    pos = pos[which.max(original_min)],
    age = first(age),
    ss_ratio = mean(minutesPlayed, na.rm = TRUE) / sum(original_min),
    playing_time_min = sum(original_min),
    playing_time_mp = sum(playing_time_mp),
    across(
      all_of(performance_vars),
      ~ weighted.mean(.x, w = original_min, na.rm = TRUE)
    ),
    .groups = "drop"
  ) 

nrow(cleaned_data)
funnel["after_merging_clubs"] <- nrow(cleaned_data)

#Make players have just one position. We keep their main one. 
#They are used for imputation and plots, so we want rare labels ("DF,MF", f.ex.),
#not to form separate groups.

cleaned_data <- cleaned_data %>%
  mutate(pos = str_extract(pos, "^[A-Z]{2}"))

#### DATA QUALITY

# We keep players with at least 900 minutes, so stats are not biased by short
# playing time (a player with one goal in his only game). This is done AFTER
# merging clubs so that, for example, 500 + 500 minutes in two clubs is not lost.
cleaned_data = cleaned_data %>% filter(playing_time_min>=900)
nrow(cleaned_data)
funnel["min_900_minutes"] <- nrow(cleaned_data)
# SofaScore minutes should be (almost) the same as FBref minutes. If they differ
# a lot, the SofaScore stats belong to a different sample and are not reliable
# (f.ex. Endrick: 1215 FBref minutes but only 11 SofaScore minutes -> 0% pass accuracy).
# Players without SofaScore data (ss_ratio is NA) are also removed here.
cleaned_data %>%
  filter(is.na(ss_ratio) | ss_ratio < 0.8 | ss_ratio > 1.2) %>%
  select(player, team, pos, playing_time_min, ss_ratio)

cleaned_data <- cleaned_data %>% filter(ss_ratio > 0.8, ss_ratio < 1.2)
nrow(cleaned_data)
funnel["sofascore_minutes_ok"] <- nrow(cleaned_data)
# Some statistics are matched by player name, so two different players with the
# same name share the same values (f.ex., two Nicolás González have identical
# xG/xA/shots). If two players with the same name have identical np_xg_p90 we
# cannot tell whose stats they are, so we remove both.

cleaned_data %>%
  group_by(player) %>%
  filter(n() > 1, n_distinct(np_xg_p90) == 1) %>%
  select(player, born, team, np_xg_p90)

cleaned_data <- cleaned_data %>%
  group_by(player) %>%
  filter(n() == 1 | n_distinct(np_xg_p90) > 1) %>%
  ungroup()

nrow(cleaned_data)
funnel["no_duplicated_names"] <- nrow(cleaned_data)



##### MISSING VALUES (NA's)


cleaned_data %>%
  mutate(NA_count = rowSums(is.na(across(all_of(performance_vars))))) %>%
  filter(NA_count > 0) %>%
  arrange(desc(NA_count)) %>%
  select(player, team, pos, NA_count) 

cleaned_data <- cleaned_data %>%
  filter(rowSums(is.na(across(all_of(performance_vars)))) < 21)

nrow(cleaned_data)
funnel["less_than_21_NA"] <- nrow(cleaned_data)
funnel
# table for the report: how many players are lost in each step
# 1560 player-club rows -> 1509 players after merging clubs -> 905 with >= 900 min
# -> 861 with consistent SofaScore minutes -> 859 after removing duplicated names.
# The NA filter removes nobody: no player had 21 or more missing variables.

# Players with a lot of NAs (at least 21 of the 35 variables) have almost no
# information, and imputing most of their profile would be inventing it, so we
# remove them. The rest only miss a few variables.


colSums(is.na(cleaned_data[performance_vars])) %>% .[.>0]
#With this command, we see which are the variables with NA's. 

# We keep a copy WITH the NAs for the classification part. The imputation below uses the
# position, and position is what the classifier predicts, so using the imputed data there
# would leak the answer into the predictors (data leakage).
data_with_na <- cleaned_data


cleaned_data <- cleaned_data %>%
  group_by(pos) %>%
  mutate(across(all_of(performance_vars),
                ~ if_else(is.na(.x), mean(.x, na.rm = TRUE), .x))) %>%
  ungroup()

#We replaced the NA values with the mean value for the players' position (if a striker's np_xg_p90 value is 
#missing, it will be replaced with the average striker's np_xg_p90 value, instead of taking the mean np_xg_p90 for
#the whole dataset). That way, we can keep as many players as possible without introducing variables that 
#could distort our analysis.

sum(!complete.cases(cleaned_data[performance_vars]))
#We check that we have taken out every single NA value

#### EXPLORATORY DATA ANALYSIS

# A quick look at the final dataset before modelling: how many players per position and league,
# the range of each variable, and whether some variables already separate positions.

table(cleaned_data$pos)
table(cleaned_data$league)
summary(cleaned_data[performance_vars])

# Two variables by position: one defensive and one attacking
ggplot(cleaned_data, aes(x = pos, y = clearances_p90, fill = pos)) +
  geom_boxplot() +
  labs(title = "Clearances per 90 by position", x = "Position", y = "Clearances per 90") +
  theme_minimal()

ggplot(cleaned_data, aes(x = pos, y = np_xg_p90, fill = pos)) +
  geom_boxplot() +
  labs(title = "Non-penalty xG per 90 by position", x = "Position", y = "npxG per 90") +
  theme_minimal()


#### SCALING
scaled_data = scale(cleaned_data[performance_vars])
#we need to standardize the variables, given that they are in different scales. in this case, the previously
#identified `performance_vars` are the ones affected by this, the numeric variables which we are going to use
#for subsequent analysis.

sum(is.na(scaled_data))
#now, after scaling, we prove that we have no NA's.

#### PCA: first approach
pca = prcomp(scaled_data, center = FALSE, scale. = FALSE)
summary(pca)

#With the 35 variables we need about 11 components to reach 80% of the variance. We need to take out redundant ones,
#because we understand that they carry overlapping information. We keep just one of them.
cor_matrix <- cor(cleaned_data[performance_vars])

high_cor <- which(abs(cor_matrix) > 0.8 & upper.tri(cor_matrix), arr.ind=TRUE) #highest correlations, avoiding the same variable compared to itself.

data.frame(var1 = rownames(cor_matrix)[high_cor[, 1]],
           var2 = colnames(cor_matrix)[high_cor[, 2]],
           r    = round(cor_matrix[high_cor], 2)) %>%
  arrange(desc(abs(r)))


#With a correlation above 0.8, two variables carry almost the same information, so we only need one of them.
#In every pair of the table we remove one variable and keep the one that is more informative:
# - np_xg_p90 instead of shots_p90, gls_p90 and bigChancesMissed_p90: xG measures the quality of the chances, not only
# how many there are. Goals and big chances missed are rare events, so they are noisier.
# - xa_p90 instead of key_passes_p90 and bigChancesCreated_p90: same idea, xA takes into account the quality of the pass.
# - accurateFinalThirdPasses_p90 instead of accurateOppositionHalfPasses_p90: the latter is correlated with the final
# third passes (0.87) and also with touches_p90 (0.81), so removing it solves both pairs.
# - groundDuelsWonPercentage instead of totalDuelsWonPercentage: the total is a mix of ground and aerial duels,
# and we keep both of those separately.
# - blockedShots_p90 stays, because its only high correlation was with shots_p90, which is already removed.

redundant_vars <- c("shots_p90", "gls_p90", "bigChancesMissed_p90",
                    "key_passes_p90", "bigChancesCreated_p90",
                    "accurateOppositionHalfPasses_p90", "totalDuelsWonPercentage")

remaining_vars <- setdiff(performance_vars, redundant_vars)

# We also want to take out variables that are not related to any other one.
# For each variable we take its highest correlation with the rest. If it is low,
# the variable shares almost no information with the others, so the PCA cannot
# summarise it and it only increases the number of components we need.
# This does NOT mean the variable is useless (it carries information that no other variable has).

cor_remaining <- abs(cor(cleaned_data[remaining_vars]))
diag(cor_remaining) <- 0   # each variable has correlation 1 with itself, we ignore that
max_cor <- apply(cor_remaining, 1, max)
sort(round(max_cor, 2))    # the table we use to justify the cut

isolated_vars <- names(max_cor[max_cor < 0.45])
isolated_vars  # np_g_minus_xg_p90 is no longer isolated after the per-90 fix

pca_vars <- setdiff(remaining_vars, isolated_vars)
length(pca_vars)

scaled_data <- scale(cleaned_data[pca_vars])
sum(is.na(scaled_data)) 

pca <- prcomp(scaled_data, center = FALSE, scale. = FALSE)
summary(pca)

var_explained <- pca$sdev^2 / sum(pca$sdev^2)

# Scree plot: variance/inertia explained by each component. Used to justify how many PCs we keep.
fviz_eig(pca, ncp = 12, addlabels = TRUE)

# Weight of each variable in the first 3 components. A variable with a large
# (positive or negative) loading is important for that component. We use them to give a meaning to each PC.
round(pca$rotation[, 1:3], 2)

# Same information as a plot: the 12 variables that contribute most to PC1 and PC2
fviz_pca_var(pca, select.var = list(contrib = 12), repel = TRUE)

# PCA plot by position, does a defender play statistically like a defender and a forward like a forward?
datos_pca <- as.data.frame(pca$x[, 1:2])
datos_pca$pos <- cleaned_data$pos

ggplot(datos_pca, aes(x = PC1, y = PC2, color = pos)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(title = "Players by PC1 and PC2", 
       x = paste0("PC1 (", round(var_explained[1] * 100, 1), "% of variance)"),
       y = paste0("PC2 (", round(var_explained[2] * 100, 1), "% of variance)")) +
  theme_minimal()

# PC1 clearly separates defenders (defensive actions) from forwards.
# Midfielders are spread all over the plot: some are more defensive and some more attacking,
# so being a MF does not determine your playing style.
# PC2 can show different types of players inside the same position (e.g. creators vs finishers).

#While traditional positions give us a good starting point, the heavy overlap between players shows that position
#labels alone are not enough. Therefore, the logical next step is to use K-Means clustering to discover the actual
#playing styles in the data, without telling the algorithm their positions in advance.

#### K-MEANS (all players)

n_pcs <- which(cumsum(var_explained) >= 0.80)[1]   # first number of PCs reaching 80% of the variance
n_pcs
datos_kmeans <- as.data.frame(pca$x[, 1:n_pcs])

set.seed(123)
fviz_nbclust(datos_kmeans, kmeans, method = "wss", nstart = 25, k.max = 10)          # elbow
set.seed(123)
fviz_nbclust(datos_kmeans, kmeans, method = "silhouette", nstart = 25, k.max = 10)   # silhouette
# The elbow is not sharp: the largest drop is from k = 1 to k = 2 and then the WSS decreases slowly.
# The silhouettes highest value is in k = 2 (0.27 silhouette width) and k = 3 is second (0.25 silhouette width). We keep k = 3 because
# 2 groups only separate defensive vs attacking players, while 3 gives interpretable profiles.
# All silhouette values are low (< 0.3): the groups overlap, playing styles are closer to a continuum.
k <- 3
set.seed(123)   # seed right before kmeans, so the result is reproducible
km <- kmeans(datos_kmeans, centers = k, nstart = 25)

cleaned_data$cluster <- as.factor(km$cluster)
tabla_posiciones <- table(cleaned_data$pos, cleaned_data$cluster)
print(tabla_posiciones)

# We can say that, cluster 1 = finishers (111 FW + 70 MF, highest npxG), cluster 2 = creators (204 MF, highest xA
# and final-third passes), cluster 3 = defensive players (297 DF + 137 MF, most clearances and aerial duels).
# DF and FW match their position almost perfectly; MF are split across the three profiles.

#This shows, as seen in the previous plot, that while the FW and DF have a really determined role, the MF-s may have
#much more different roles or styles.

#cluster scatter plot
cleaned_data$PC1 <- pca$x[, 1]
cleaned_data$PC2 <- pca$x[, 2]

ggplot(cleaned_data, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(size = 2, alpha = 0.8) +
  stat_ellipse(level = 0.68, linetype = "dashed") + # draws an oval around each group
  scale_color_manual(
    values = c("1" = "#E41A1C", "2" = "#377EB8", "3" = "#4DAF4A"),
    labels = c("1" = "Finishers", "2" = "Creators", "3" = "Defensive")) +
  labs(
    title = "Player profiles identified by K-Means (k = 3)",
    subtitle = "The algorithm groups players by playing style, not by position",
    x = paste0("PC1 (", round(var_explained[1] * 100, 1), "% of variance)"),
    y = paste0("PC2 (", round(var_explained[2] * 100, 1), "% of variance)")
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Average of the variables used in the PCA for each cluster. It shows what defines each profile.
cleaned_data %>%
  group_by(cluster) %>%
  summarise(across(all_of(pca_vars), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf)

#### CLUSTERING BY POSITION

#Once taken the overview, we ended up with some player profiles, so now, we are going
#to dig into these profiles by determining each positions different profiles and how many of each are there.

##### forwards

prepared_data_fw <- cleaned_data %>% 
  filter(str_detect(pos, "^FW")) %>%
  select(all_of(pca_vars)) %>%
  as.data.frame()


player_names_fw <- cleaned_data %>%
  filter(str_detect(pos, "^FW")) %>%
  pull(player)

rownames(prepared_data_fw) = make.unique(player_names_fw)
#so that names appear next to every point instead of row IDs in the plots.

#First of all, as before, we scale the data
scaled_data_fw <- scale(prepared_data_fw)

set.seed(123)
fviz_nbclust(scaled_data_fw, kmeans, method = "wss", nstart = 25, k.max = 8)         # elbow
set.seed(123)
fviz_nbclust(scaled_data_fw, kmeans, method = "silhouette", nstart = 25, k.max = 8)  # silhouette

#Choose k looking at the elbow and silhouette plots. As with all players, the silhouette is highest
#for k = 2 (0.22) and k = 3 comes second (0.12); the elbow is not sharp. We keep k = 2 because it is 
#the number of clusters suggested by the silhouette method.

k_fw <- 2
set.seed(123)
km_fw <- kmeans(scaled_data_fw, centers = k_fw, nstart = 25)
table(km_fw$cluster)

#Visualization of the two FW profiles
fviz_cluster(
  km_fw,
  data = scaled_data_fw,
  geom = c("point", "text"),
  repel = TRUE,
  show.clust.cent = TRUE,
  labelsize = 7
)

prepared_data_fw %>%
  mutate(cluster = km_fw$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

# a few players of each cluster, to give a name to each profile
data.frame(player = player_names_fw, cluster = km_fw$cluster) %>%
  group_by(cluster) %>%
  slice_head(n = 8)

# hierarchical clustering with the same data and comparison with k-means

# We use Ward linkage: at each step it joins the two groups that increase the within-cluster
# sum of squares the least, which is what k-means minimises, so both methods have the same goal.

# we tried with single, complete and average linkage, and got one huge cluster and a few tiny ones (outliers). the same happened with other positions.

dist_fw <- dist(scaled_data_fw, method = "euclidean")
table(cutree(hclust(dist_fw, method = "single"), k = 2))
table(cutree(hclust(dist_fw, method = "complete"), k = 2))
table(cutree(hclust(dist_fw, method = "average"), k = 2))


hc_fw <- hclust(dist_fw, method = "ward.D2")
fviz_dend(hc_fw, k = 2, show_labels = FALSE, main = "Dendrogram - forwards") + theme(legend.position = "none")
hc_clusters_fw <- cutree(hc_fw, k = 2)
table(kmeans = km_fw$cluster, hclust = hc_clusters_fw)
mean(silhouette(km_fw$cluster, dist_fw)[, 3])
mean(silhouette(hc_clusters_fw, dist_fw)[, 3])
adjustedRandIndex(km_fw$cluster, hc_clusters_fw)
# ARI k-means vs Ward = 0.62.

#We can see that, cluster 2 = creative/wide forwards (Brahim Diaz, Griezmann) and 1 = box strikers (high xG, aerial duels),
#Both methods give similar but not identical clusters, however Hierarchical Clustering tends to assign more players into the
#"creative" cluster, this may be due to the goals scored and similar variables.

##### midfielders
prepared_data_mf <- cleaned_data %>% 
  filter(str_detect(pos, "^MF")) %>%
  select(all_of(pca_vars)) %>%
  as.data.frame()


player_names_mf <- cleaned_data %>%
  filter(str_detect(pos, "^MF")) %>%
  pull(player)

rownames(prepared_data_mf) = make.unique(player_names_mf)
#so that names appear next to every point instead of row IDs.

scaled_data_mf <- scale(prepared_data_mf)

set.seed(123)
fviz_nbclust(scaled_data_mf, kmeans, method = "wss", nstart = 25, k.max = 8)         # elbow
set.seed(123)
fviz_nbclust(scaled_data_mf, kmeans, method = "silhouette", nstart = 25, iter.max = 50, k.max = 8)  # silhouette

#As with the FW-s, the silhouette shows that 2 clusters is the optimal number of clusters, however, this time the 
#3 clusters value is much closer than before, showing again that the midfielders are more flexible players than the DF and FW

k_mf <- 2
set.seed(123)
km_mf <- kmeans(scaled_data_mf, centers = k_mf, nstart = 25)
table(km_mf$cluster)
#This split is close to half and half which we find curious

fviz_cluster(
  km_mf, data = scaled_data_mf,
  geom = c("point"), #in this one we haven't added the names to the points, can be added by using "text" as in the forwards' one. it's difficult to distinguish the names (they overlap) so it's taken away due to that.
  repel = TRUE,
  show.clust.cent = TRUE
)
#We can see in the plot that dimension 1 makes almost the whole split

prepared_data_mf %>%
  mutate(cluster = km_mf$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

# a few players of each cluster
data.frame(player = player_names_mf, cluster = km_mf$cluster) %>%
  group_by(cluster) %>%
  slice_head(n = 8)

# hierarchical clustering and comparison
dist_mf <- dist(scaled_data_mf, method = "euclidean")
hc_mf <- hclust(dist_mf, method = "ward.D2")
fviz_dend(hc_mf, k = 2, show_labels = FALSE, main = "Dendrogram - midfielders") + theme(legend.position = "none")
hc_clusters_mf <- cutree(hc_mf, k = 2)
table(kmeans = km_mf$cluster, hclust = hc_clusters_mf)
mean(silhouette(km_mf$cluster, dist_mf)[, 3])
mean(silhouette(hc_clusters_mf, dist_mf)[, 3])
adjustedRandIndex(km_mf$cluster, hc_clusters_mf)
# ARI k-means vs Ward = 0.71.

#kmeans 1 -> hclust 2 = playmakers / holding midfielders, in this cluster we find a more conservative/ defensive profile
#kmeans 2 -> hclust 1 = offensive midfielders or wingers in this clusters we find the offensive ones
# Both methods agree on the attackers and playmakers

##### defenders
prepared_data_df <- cleaned_data %>% 
  filter(str_detect(pos, "^DF")) %>%
  select(all_of(pca_vars)) %>%
  as.data.frame()


player_names_df <- cleaned_data %>%
  filter(str_detect(pos, "^DF")) %>%
  pull(player)

rownames(prepared_data_df) = make.unique(player_names_df)
#so that names appear next to every point instead of row IDs.

scaled_data_df <- scale(prepared_data_df)
set.seed(123)
fviz_nbclust(scaled_data_df, kmeans, method = "wss", nstart = 25, k.max = 8)         # elbow
set.seed(123)
fviz_nbclust(scaled_data_df, kmeans, method = "silhouette", nstart = 25, k.max = 8)  # silhouette

#Same as with the previous positions, k = 2 is the best approach

k_df <- 2
set.seed(123)
km_df <- kmeans(scaled_data_df, centers = k_df, nstart = 25)
table(km_df$cluster)



fviz_cluster(
  km_df,
  data = scaled_data_df, 
  geom = c("point"),
  repel = TRUE,
  show.clust.cent = TRUE
)
prepared_data_df %>%
  mutate(cluster = km_df$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

# a few players of each cluster
data.frame(player = player_names_df, cluster = km_df$cluster) %>%
  group_by(cluster) %>%
  slice_head(n = 8)

# hierarchical clustering and comparison
dist_df <- dist(scaled_data_df, method = "euclidean")
hc_df <- hclust(dist_df, method = "ward.D2")
fviz_dend(hc_df, k = 2, show_labels = FALSE, main = "Dendrogram - defenders") +
  theme(legend.position = "none")
hc_clusters_df <- cutree(hc_df, k = 2)
table(kmeans = km_df$cluster, hclust = hc_clusters_df)
mean(silhouette(km_df$cluster, dist_df)[, 3])
mean(silhouette(hc_clusters_df, dist_df)[, 3])
adjustedRandIndex(km_df$cluster, hc_clusters_df)
# ARI k-means vs Ward = 0.65.

#kmeans 1 -> hclust 2 = classic centre-backs (most clearances 5.43, aerial duels 58.3%).
#kmeans 2 -> hclust 1 = full backs/ball-playing defenders, here we can find players with higher values on the offensive stats
#(accurateFinalThirdPasses_p90 9.93, successfulDribbles_p90 0.67 and etc),

#Both methods agree again in both of the groups but as with the previous positions, a few players change group.



#### SENSITIVITY ANALYSIS, ARE THE PROFILES THE SAME WITHOUT THE BUNDESLIGA?
# We repeat k-means for each position only with Premier League and LaLiga players
# and check if those players end up in the same clusters as before.
# Cluster numbers are arbitrary, so if each row of the table has one big cell, 
#our profiles do not depend on which leagues we include.

no_bundes_fw <- !str_detect(cleaned_data$league[cleaned_data$pos == "FW"], "Bundesliga")
set.seed(123)
km_fw_2l <- kmeans(scale(prepared_data_fw[no_bundes_fw, ]), centers = k_fw, nstart = 25)
table(three_leagues = km_fw$cluster[no_bundes_fw], two_leagues = km_fw_2l$cluster)

no_bundes_mf <- !str_detect(cleaned_data$league[cleaned_data$pos == "MF"], "Bundesliga")
set.seed(123)
km_mf_2l <- kmeans(scale(prepared_data_mf[no_bundes_mf, ]), centers = k_mf, nstart = 25)
table(three_leagues = km_mf$cluster[no_bundes_mf], two_leagues = km_mf_2l$cluster)

no_bundes_df <- !str_detect(cleaned_data$league[cleaned_data$pos == "DF"], "Bundesliga")
set.seed(123)
km_df_2l <- kmeans(scale(prepared_data_df[no_bundes_df, ]), centers = k_df, nstart = 25)
table(three_leagues = km_df$cluster[no_bundes_df], two_leagues = km_df_2l$cluster)

# Same check as one number per position (ARI close to 1 = profiles do not change)
adjustedRandIndex(km_fw$cluster[no_bundes_fw], km_fw_2l$cluster)
adjustedRandIndex(km_mf$cluster[no_bundes_mf], km_mf_2l$cluster)
adjustedRandIndex(km_df$cluster[no_bundes_df], km_df_2l$cluster)

# Most players keep their group without the Bundesliga (FW 87/88, MF 271/283, DF 234/235;
# ARI 0.95, 0.84, 0.98), so the profiles do not depend on the leagues included.



#### CLASSIFICATION, CAN WE PREDICT THE POSITION FROM THE STATS?

# Here, we train a classification tree with part of the players (train) and check it with the rest (test).
#We used "data_with_na", because, in previous parts of the analysis (Missing Values section), we ended up filling NA's with the mean of the position, 
#and the position is exactly what we want to predict in this part (possible data leakage). rpart can handle NA's.
datos_clas <- data.frame(pos = factor(data_with_na$pos), data_with_na[pca_vars])

#70-30 train/test split, while keeping the proportion for each position in both sets (stratified sampling).
#if we used 80/20, the test set would have too few forwards. 
set.seed(123)
train_index <- createDataPartition(datos_clas$pos, p = 0.7, list = FALSE)
train_data <- datos_clas[train_index, ]
test_data  <- datos_clas[-train_index, ]

# Check that both sets have the same proportion of positions
prop.table(table(train_data$pos))
prop.table(table(test_data$pos))

#We have to train the classification tree (in this case, by using 10-fold cross-validation)
set.seed(123)
tree_full <- rpart(
  pos ~ .,
  data = train_data,
  method = "class",
  control = rpart.control(cp = 0, xval = 10)
)
plotcp(tree_full)
#by using cp = 0, tree tends to be overfit. we want to see all of the possibilities and then 
#take the one with the lowest cross-validation error and prune the tree accordingly 

cp_opt <- tree_full$cptable[
  which.min(tree_full$cptable[, "xerror"]), "CP"
]
tree_pruned <- prune(tree_full, cp = cp_opt)
rpart.plot(tree_pruned)

#the predictions themselves
pred_train <- predict(tree_pruned, newdata = train_data, type = "class")
pred_test  <- predict(tree_pruned, newdata = test_data,  type = "class")
pred_test_full <- predict(tree_full, newdata = test_data, type = "class")

#test set results
confusionMatrix(pred_test, test_data$pos, mode="everything")

#accuracy. 
#we compare train vs test, to see if there is overfitting (train being way higher than test)
#and pred_test (the pruned one) with pred_test_full, to see if the pruning was worth it.
mean(pred_train == train_data$pos)
mean(pred_test == test_data$pos)
mean(pred_test_full == test_data$pos)
# Train 86.0% vs test 84.0%: very small difference, so the pruned tree is not overfitted.

#variable importance while branching tree
round(tree_pruned$variable.importance, 1)

#Results:
# - Overall accuracy of 84.05% on the test set (86.0% on train)
# - F1 is similar for the three positions (DF 0.87, FW 0.79, MF 0.83). FW has the lowest F1 (0.79), probably because it is the smallest group, but it is still decent.
# - DF and FW are confused only once, probably because of a really offensive left or right back (Christian Günter, in this case). 
#However, the majority of errors involve MF (14 MFs are predicted as DF, 8 MFs as FW,
# 11 DFs as MF, and 7 FWs as MF.). This agrees with the clustering: midfielders are the
# "intermediate" profile. 
# - Most important variables: clearances, possession won in the attacking third and ball
# recoveries, in other words, defensive work and how high up the pitch a player recovers the ball.
# - Pruned tree is slightly less accurate than the full one (84% vs 86%). Given the low difference,
# and considering that it is less complex and easier to interpret, we keep the pruned one.
