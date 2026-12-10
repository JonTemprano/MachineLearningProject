#Possible ways to direct this analysis:
# Classification:
#   - Take into account certain variables, understand how they work / influence and try to predict positions of
#     the players (train/test split, understanding which have more importance than the other ones, f. ex.)
# 
# Clustering:
#   - Understanding different profiles/playstyles of players based on the stats. Does 'el ojímetro' or what's seen
#     by the human eye (scouts, coaches, GMs...) match what the data shows?
#   - Up to which point do these identified profiles match the traditional football positions?
#   - Calculate no. of clusters based on elbow method.
#   - Or use hierarchical and compare both methods.

# PCA:
#   - Create components to identify which variables/dimensions explain differences among players.
#   - Representing players in 2D graphs, based on the components.
#   - Analyse possible patterns related to positions.



####SETUP

library(tidyverse)
library(factoextra)
library(rpart)
library(cluster)
library(mclust)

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

#These ones above are all the performance variables available after cleaning. They will later be used 
#for PCA, clustering...

# Dividing by zero (or the source itself) can leave Inf/NaN values (e.g. one
# player has an infinite tackles_won_p90). We turn them into NA, which will be handled
# later on with the rest of missing values.

#(at first, we had a case of a variable which got to infinite, and we had to manually correct that error.
#putting this command here makes us prevent it).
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
    pos = pos[which.max(original_min)],   # position at the club where he played the most minutes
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
# merging clubs so that, e.g., 500 + 500 minutes in two clubs is not lost.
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
#because we understand that they carry the same information. We keep just one of them
cor_matrix <- cor(cleaned_data[performance_vars])

high_cor <- which(abs(cor_matrix) > 0.8 & upper.tri(cor_matrix), arr.ind=TRUE) #highest correlations, avoiding the same variable compared to itself.

data.frame(var1 = rownames(cor_matrix)[high_cor[, 1]],
           var2 = colnames(cor_matrix)[high_cor[, 2]],
           r    = round(cor_matrix[high_cor], 2)) %>%
  arrange(desc(abs(r)))

#these are the ones we take out.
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

# Scree plot: variance explained by each component. Used to justify how many PCs we keep.
fviz_eig(pca, ncp = 12, addlabels = TRUE)

# weight of each variable in the first 3 components. A variable with a large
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
# PC2 shows different types of players inside the same position (e.g. creators vs finishers).

#While traditional positions give us a good starting point, the heavy overlap between players shows that position labels alone are not enough. 
#Therefore, the logical next step is to use K-Means clustering to discover the actual playing styles in the data, without telling the algorithm their positions in advance.


#### K-MEANS (all players)

n_pcs <- which(cumsum(var_explained) >= 0.80)[1]   # first number of PCs reaching 80% of the variance
n_pcs
datos_kmeans <- as.data.frame(pca$x[, 1:n_pcs])

set.seed(123)
fviz_nbclust(datos_kmeans, kmeans, method = "wss", nstart = 25, k.max = 10)          # elbow
set.seed(123)
fviz_nbclust(datos_kmeans, kmeans, method = "silhouette", nstart = 25, k.max = 10)   # silhouette
# The elbow is not sharp: the largest drop is from k = 1 to k = 2 and then the WSS decreases slowly.
# The silhouette is highest for k = 2 (0.27) and k = 3 is second (0.25). We keep k = 3 because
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

#cluster scatter plot
cleaned_data$PC1 <- pca$x[, 1]
cleaned_data$PC2 <- pca$x[, 2]

ggplot(cleaned_data, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(size = 2, alpha = 0.8) +
  stat_ellipse(level = 0.68, linetype = "dashed") + # draws an oval around each group
  scale_color_manual(values = c("1" = "#E41A1C", "2" = "#377EB8", "3" = "#4DAF4A")) +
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

#### HIERARCHICAL CLUSTERING (all players) AND COMPARISON WITH K-MEANS
# Same data as k-means (the 8 PCs) and Euclidean distance, so that the comparison is fair.
distance_matrix <- dist(datos_kmeans, method = "euclidean")

# First we try the three linkages seen in class (single, complete and average)
table(cutree(hclust(distance_matrix, method = "single"), k = 3))    # 857 - 1 - 1
table(cutree(hclust(distance_matrix, method = "complete"), k = 3))  # 758 - 79 - 22
table(cutree(hclust(distance_matrix, method = "average"), k = 3))   # 844 - 13 - 2
# All of them give one huge group and very small ones (1-2 outlier players):
#  - single linkage uses the distance between the two CLOSEST players of each group, so groups
#    grow by "chaining" one player after another and almost everybody ends in the same cluster.
#  - complete and average linkage are less extreme, but a few very unusual players are still
#    so far from the rest that they form their own clusters.
# These clusters do not describe playing profiles, and they cannot be compared with k-means.

# Therefore we use Ward linkage. At each step, Ward joins the two clusters whose union
# increases the within-cluster sum of squares (WCSS) the least.
#  - It is still hierarchical clustering (same algorithm, same dendrogram); only the rule
#    to decide which two groups are joined changes.
#  - WCSS is exactly what k-means minimises, so both methods have the same objective.
#    Any difference between them comes from how they search (step by step vs iterative
#    reassignment), which makes the comparison fair.
#  - It gives groups of similar size (535 - 226 - 98), comparable to the k-means clusters.

hc_ward <- hclust(distance_matrix, method = "ward.D2")
hc_clusters <- cutree(hc_ward, k = 3)
table(hc_clusters)
p <- fviz_dend(hc_ward, k = 3, show_labels = FALSE, lwd = 0.4, main = "Dendrogram - all players"
) +
  scale_linewidth_identity() +
  theme(legend.position = "none")

p


# Comparison: the cluster numbers are arbitrary (cluster 1 of k-means can be cluster 2 of hclust),
# so in the table we look for one big cell in each row.
table(kmeans = km$cluster, hclust = hc_clusters)
mean(silhouette(km$cluster, distance_matrix)[, 3])
mean(silhouette(hc_clusters, distance_matrix)[, 3])
adjustedRandIndex(km$cluster, hc_clusters)          # k-means vs hclust
adjustedRandIndex(km$cluster, cleaned_data$pos)     # k-means clusters vs positions
adjustedRandIndex(hc_clusters, cleaned_data$pos)    # hclust clusters vs positions

# Result: both methods agree on the finishers (165/182) and the defensive players (434/435),
# but hclust splits the "creators" cluster (91/91/60): it is the least defined profile.
table(cleaned_data$pos, hc_clusters)  # hclust clusters vs positions

#### CLUSTERING BY POSITION

# Inside each position we look for different profiles. We use the same variables as the PCA
# and standardize them again inside each position.

##### forwards

prepared_data_fw <- cleaned_data %>% 
  filter(str_detect(pos, "^FW")) %>%
  select(all_of(pca_vars)) %>%
  as.data.frame()


player_names_fw <- cleaned_data %>%
  filter(str_detect(pos, "^FW")) %>%
  pull(player)

rownames(prepared_data_fw) = make.unique(player_names_fw)
#so that names appear next to every point instead of row IDs.

scaled_data_fw <- scale(prepared_data_fw)

set.seed(123)
fviz_nbclust(scaled_data_fw, kmeans, method = "wss", nstart = 25, k.max = 8)         # elbow
set.seed(123)
fviz_nbclust(scaled_data_fw, kmeans, method = "silhouette", nstart = 25, k.max = 8)  # silhouette

#Choose k looking at the elbow and silhouette plots. As with all players, the silhouette is highest
#for k = 2 (0.22) and k = 3 comes second (0.12); the elbow is not sharp. We keep k = 3 so that each
#position has three interpretable profiles. The low values mean the profiles overlap.

k_fw <- 3
set.seed(123)
km_fw <- kmeans(scaled_data_fw, centers = k_fw, nstart = 25)
table(km_fw$cluster)


fviz_cluster(
  km_fw,
  data = scaled_data_fw,
  geom = c("point"),
  repel = TRUE,
  show.clust.cent = TRUE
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
dist_fw <- dist(scaled_data_fw, method = "euclidean")
hc_fw <- hclust(dist_fw, method = "ward.D2")
fviz_dend(hc_fw, k = 3, show_labels = FALSE, main = "Dendrogram - forwards") + theme(legend.position = "none")
hc_clusters_fw <- cutree(hc_fw, k = 3)
table(kmeans = km_fw$cluster, hclust = hc_clusters_fw)
mean(silhouette(km_fw$cluster, dist_fw)[, 3])
mean(silhouette(hc_clusters_fw, dist_fw)[, 3])
adjustedRandIndex(km_fw$cluster, hc_clusters_fw)

# We can see that, k-means 1 = creative/wide forwards (Saka, Griezmann), 2 = box strikers (high xG, aerial duels),
# 3 = hybrid forwards. Both methods agree on the box strikers (58/62); the hybrid group is not stable.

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

#Choose k looking at the elbow and silhouette plots. As with all players, the silhouette is highest
#for k = 2 (0.16) and k = 3 comes second (0.14); the elbow is not sharp. We keep k = 3 so that each
#position has three interpretable profiles. The low values mean the profiles overlap.

k_mf <- 3
set.seed(123)
km_mf <- kmeans(scaled_data_mf, centers = k_mf, nstart = 25)
table(km_mf$cluster)


fviz_cluster(
  km_mf, data = scaled_data_mf,
  geom = c("point"),
  repel = TRUE,
  show.clust.cent = TRUE
)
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
fviz_dend(hc_mf, k = 3, show_labels = FALSE, main = "Dendrogram - midfielders") + theme(legend.position = "none")
hc_clusters_mf <- cutree(hc_mf, k = 3)
table(kmeans = km_mf$cluster, hclust = hc_clusters_mf)
mean(silhouette(km_mf$cluster, dist_mf)[, 3])
mean(silhouette(hc_clusters_mf, dist_mf)[, 3])
adjustedRandIndex(km_mf$cluster, hc_clusters_mf)

# 1 = attacking / wide midfielders (169: Abde, Moleiro, Iwobi; dribbles 1.18, npxG 0.19, fewer touches),
# 2 = ball-dominant playmakers (68: most touches 75.9, final-third passes 17.6, xGBuildup 0.47),
# 3 = defensive midfielders (174: most tackles 1.25, interceptions 1.07, clearances 1.95).
# Both methods agree on the attacking (147/169) and defensive midfielders (150/174); hclust
# splits the playmakers (41/27), the smallest and least defined group.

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

#Choose k looking at the elbow and silhouette plots. As with all players, the silhouette is highest
#for k = 2 (0.19) and k = 3 comes second (0.17); the elbow is not sharp. We keep k = 3 so that each
#position has three interpretable profiles. The low values mean the profiles overlap.

k_df <- 3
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
fviz_dend(hc_df, k = 3, show_labels = FALSE, main = "Dendrogram - defenders") +
  theme(legend.position = "none")
hc_clusters_df <- cutree(hc_df, k = 3)
table(kmeans = km_df$cluster, hclust = hc_clusters_df)
mean(silhouette(km_df$cluster, dist_df)[, 3])
mean(silhouette(hc_clusters_df, dist_df)[, 3])
adjustedRandIndex(km_df$cluster, hc_clusters_df)

# 1 = ball-playing defenders (58: 89% passing, 82.8 touches, xGBuildup 0.49; Upamecano, Balde, Robertson),
# 2 = full-backs (102: most tackles 1.32, dribbles 0.66, dribbled past 0.84; Wan-Bissaka),
# 3 = classic centre-backs (164: most clearances 5.68, aerial duels 58.7%).
# Both methods agree on the centre-backs (150/164) and the full-backs (85/102); hclust splits the
# ball-playing defenders (28/25): they share traits with both other groups.


#### SENSITIVITY ANALYSIS, ARE THE PROFILES THE SAME WITHOUT THE BUNDESLIGA?
# We repeat k-means for each position only with Premier League and LaLiga players
# and check if those players end up in the same clusters as before.
# Cluster numbers are arbitrary (cluster 1 with 3 leagues can be cluster 2 with 2 leagues), so
# if each row of the table has one big cell, our profiles do not depend on which leagues we include.

no_bundes_fw <- !str_detect(cleaned_data$league[cleaned_data$pos == "FW"], "Bundesliga")
set.seed(123)
km_fw_2l <- kmeans(scale(prepared_data_fw[no_bundes_fw, ]), centers = 3, nstart = 25)
table(three_leagues = km_fw$cluster[no_bundes_fw], two_leagues = km_fw_2l$cluster)

no_bundes_mf <- !str_detect(cleaned_data$league[cleaned_data$pos == "MF"], "Bundesliga")
set.seed(123)
km_mf_2l <- kmeans(scale(prepared_data_mf[no_bundes_mf, ]), centers = 3, nstart = 25)
table(three_leagues = km_mf$cluster[no_bundes_mf], two_leagues = km_mf_2l$cluster)

no_bundes_df <- !str_detect(cleaned_data$league[cleaned_data$pos == "DF"], "Bundesliga")
set.seed(123)
km_df_2l <- kmeans(scale(prepared_data_df[no_bundes_df, ]), centers = 3, nstart = 25)
table(three_leagues = km_df$cluster[no_bundes_df], two_leagues = km_df_2l$cluster)

# Same check as one number per position (ARI close to 1 = profiles do not change)
adjustedRandIndex(km_fw$cluster[no_bundes_fw], km_fw_2l$cluster)
adjustedRandIndex(km_mf$cluster[no_bundes_mf], km_mf_2l$cluster)
adjustedRandIndex(km_df$cluster[no_bundes_df], km_df_2l$cluster)

# Most players keep their group without the Bundesliga (FW 86/88, MF 254/283, DF 208/235;
# ARI 0.94, 0.77, 0.75), so the profiles do not depend on the leagues included.



#### CLASSIFICATION, CAN WE PREDICT THE POSITION FROM THE STATS?
# Supervised counterpart of the clustering question. We train a classification tree (CART)
# with 70% of the players and evaluate it with the other 30% (train/test split).

# We start from the data BEFORE the position-based imputation (data_with_na), so the
# position is not used to build the predictors. Same rows and order as cleaned_data.
datos_clas <- data.frame(pos = factor(data_with_na$pos), data_with_na[pca_vars])

# Stratified split: 70% of each position goes to train, so train and test keep
# the same proportion of DF / MF / FW.
set.seed(123)
train <- unlist(lapply(split(seq_len(nrow(datos_clas)), datos_clas$pos),
                       function(rows) sample(rows, round(0.7 * length(rows)))))
prop.table(table(datos_clas$pos[train]))
prop.table(table(datos_clas$pos[-train]))

# Imputation with the median of the TRAIN set only (no position, no test information)
train_medians <- sapply(datos_clas[train, pca_vars], median, na.rm = TRUE)
for (v in pca_vars) {
  datos_clas[[v]][is.na(datos_clas[[v]])] <- train_medians[v]
}
sum(is.na(datos_clas))

# Baseline: always predicting the most frequent position. The tree must clearly beat it.
baseline <- max(prop.table(table(datos_clas$pos[-train])))
baseline

# 1) Full tree: we grow it with cp = 0 and let rpart's 10-fold cross-validation estimate the error
set.seed(123)
arbol_full <- rpart(pos ~ ., data = datos_clas[train, ], method = "class",
                    control = rpart.control(cp = 0, xval = 10))

# 2) Hyperparameter tuning: complexity parameter (cp). We keep the cp with the lowest
# cross-validation error (xerror) and prune the tree with it.
printcp(arbol_full)
plotcp(arbol_full)
cp_opt <- arbol_full$cptable[which.min(arbol_full$cptable[, "xerror"]), "CP"]
cp_opt
arbol <- prune(arbol_full, cp = cp_opt)

plot(arbol, uniform = TRUE, margin = 0.15); text(arbol, cex = 0.7)  # the pruned tree
# If you installed rpart.plot, use this instead for a prettier tree:
# rpart.plot(arbol)

# Metrics: accuracy, and precision / recall / F1 for each position.
# Accuracy alone hides errors in the smaller class (FW), so we also give per-class metrics
# and balanced accuracy (mean recall of the 3 classes).
evaluate <- function(real, pred) {
  cm <- table(real = real, predicted = pred)
  precision <- diag(cm) / colSums(cm)
  recall    <- diag(cm) / rowSums(cm)
  f1        <- 2 * precision * recall / (precision + recall)
  print(cm)
  print(round(data.frame(precision, recall, f1), 2))
  c(accuracy = mean(real == pred), balanced_accuracy = mean(recall))
}

test_real <- datos_clas$pos[-train]
pred_full <- predict(arbol_full, datos_clas[-train, ], type = "class")
pred      <- predict(arbol,      datos_clas[-train, ], type = "class")

res_full   <- evaluate(test_real, pred_full)   # full tree (overfitted?)
res_pruned <- evaluate(test_real, pred)        # pruned tree

# Comparison table for the report
round(rbind(baseline = c(accuracy = baseline, balanced_accuracy = 1/3),
            full_tree = res_full,
            pruned_tree = res_pruned), 3)

round(arbol$variable.importance, 1)            # most important variables



# Results (test set, 257 players):
#  - Baseline (always MF): 47.9% accuracy. Pruned tree: 84.8% accuracy, 0.84 balanced accuracy,
#    so the stats clearly identify the position.
#  - Full tree (11 splits) 85.2% vs pruned tree (7 splits, cp = 0.0064) 84.8%: pruning gives a
#    simpler tree with practically the same performance, so the full tree was slightly overfitted.
#  - F1 is similar for the three positions (DF 0.86, FW 0.83, MF 0.85), so the class imbalance
#    does not hide a bad performance on forwards.
#  - DF and FW are never confused with each other: all errors involve MF (16 DF and 7 FW predicted
#    as MF, 11 MF predicted as DF). This agrees with the clustering: midfielders are the
#    "intermediate" profile.
#  - Most important variables: clearances, possession won in the attacking third and ball
#    recoveries, i.e. defensive work and how high up the pitch a player recovers the ball.
# Note: the previous version gave 86%, but it imputed NAs with the position mean (data leakage).
