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
library(ggplot2)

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
  ss_wasFouled, fouls_p90, ss_minutesPlayed
  ) %>%
  filter(pos != "GK")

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
    wasFouled_p90 = wasFouled / minutesPlayed * 90
  )
#sofascore-based stats are divided by the minute count of sofascore (minutesplayed), fbref-based ones w/ fbref minute count (playing_time_min)


cleaned_data <- cleaned_data %>%
  select(-gls, -ast, -bigChancesCreated, -bigChancesMissed,
         -accurateOppositionHalfPasses, -accurateFinalThirdPasses,
         -successfulDribbles, -clearances, -blockedShots,
         -ballRecovery, -dribbledPast, -possessionWonAttThird,
         -possessionLost, -touches, -wasFouled)

# Here we convert cumulative statistics (which takes the aggregate, and not proportional values)
# into per 90 minute values, so that the performances can be compared without having to take into account 
# the minutes played. Hence, after creating the per90 variables, we take away the original ones (avoid redundancy)


performance_vars <- c(
  "sot_pct", "g_sh", "np_xg_p90", "xa_p90", "xg_chain_p90",
  "shots_p90", "key_passes_p90", "np_g_minus_xg", "xg_buildup",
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
    pos = last(pos),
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

# SofaScore minutes should be (almost) the same as FBref minutes. If they differ
# a lot, the SofaScore stats belong to a different sample and are not reliable
# (f.ex. Endrick: 1215 FBref minutes but only 11 SofaScore minutes -> 0% pass accuracy).
# Players without SofaScore data (ss_ratio is NA) are also removed here.
cleaned_data %>%
  filter(is.na(ss_ratio) | ss_ratio < 0.8 | ss_ratio > 1.2) %>%
  select(player, team, pos, playing_time_min, ss_ratio)

cleaned_data <- cleaned_data %>% filter(ss_ratio > 0.8, ss_ratio < 1.2)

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



##### MISSING VALUES (NA's)


cleaned_data %>%
  mutate(NA_count = rowSums(is.na(across(all_of(performance_vars))))) %>%
  filter(NA_count > 0) %>%
  arrange(desc(NA_count)) %>%
  select(player, team, pos, NA_count) 

cleaned_data <- cleaned_data %>%
  filter(rowSums(is.na(across(all_of(performance_vars)))) < 21)

# Players with a lot of NAs (at least 21 of the 35 variables) have almost no
# information, and imputing most of their profile would be inventing it, so we
# remove them. The rest only miss a few variables.


colSums(is.na(cleaned_data[performance_vars])) %>% .[.>0]
#With this command, we see which are the variables with NA's. 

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


#we computed the same method as before, first setting the infinite value to NA so that we could take it away.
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
cor_remaining <- abs(cor(cleaned_data[remaining_vars]))
diag(cor_remaining) <- 0   # each variable has correlation 1 with itself, we ignore that
max_cor <- apply(cor_remaining, 1, max)
sort(round(max_cor, 2))    # the table we use to justify the cut

isolated_vars <- names(max_cor[max_cor < 0.45])
isolated_vars

pca_vars <- setdiff(remaining_vars, isolated_vars)
length(pca_vars)

scaled_data <- scale(cleaned_data[pca_vars])
sum(is.na(scaled_data)) 

pca <- prcomp(scaled_data, center = FALSE, scale. = FALSE)
summary(pca)

var_explained <- pca$sdev^2 / sum(pca$sdev^2)

#grafico del pca para ver si un defensa juega estadísticamente como un defensa y un delantero como un delantero, o si cada uno hace hace datos distintos
datos_pca <- as.data.frame(pca$x[, 1:2])
datos_pca$pos <- cleaned_data$pos

ggplot(datos_pca, aes(x = PC1, y = PC2, color = pos)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(title = "Players by PC1 and PC2", 
       x = paste0("PC1 (", round(var_explained[1] * 100, 1), "% of variance)"),
       y = paste0("PC2 (", round(var_explained[2] * 100, 1), "% of variance)")) +
  theme_minimal()
#------explicacion grafo----
#vemos q is q diferencia claramente los defensas verdes (comportamientos defensivos (abajo derecha)) y los delanteros rojos(medio izquierda)
#los centrocampistas estan por todos lados, porq hacen un poco cada uno a su bola, unos mas defensibos otros mas ofensivos ---- Ser MF no determina tu estilo de juego
#en Y (PC2), se ven tipos distintos de jugadores, aunq sean de la misma posicion tienen perfiles algo distintos (unos creacion otros finalizacion)
#------------------------

#While traditional positions give us a good starting point, the heavy overlap between players shows that position labels alone are not enough. 
#Therefore, the logical next step is to use K-Means clustering to discover the actual playing styles in the data, without telling the algorithm their positions in advance.


#### K-MEANS
datos_kmeans <- as.data.frame(pca$x[, 1:8]) #hasta la variable en la q sobrepasa el 80%
wss <- sapply(1:10, function(k) {
  kmeans(datos_kmeans, centers = k, nstart = 25)$tot.withinss
})
wss

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters (k)", 
     ylab = "WSS (Within Sum of Squares)",
     main = "Elbow Method to choose K")

k <- 3 #o el 3 o el 4 pondria el 3 porq ya el 4567 no hay cambio casi
km <- kmeans(datos_kmeans, centers = k, nstart = 25)

cleaned_data$cluster <- as.factor(km$cluster)
tabla_posiciones <- table(cleaned_data$pos, cleaned_data$cluster)
print(tabla_posiciones)

#grafico de puntos cluster
cleaned_data$PC1 <- pca$x[, 1]
cleaned_data$PC2 <- pca$x[, 2]

ggplot(cleaned_data, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(size = 2, alpha = 0.8) +
  stat_ellipse(level = 0.68, linetype = "dashed") + # Esto dibuja un óvalo alrededor de cada grupo (opcional)
  scale_color_manual(values = c("1" = "#E41A1C", "2" = "#377EB8", "3" = "#4DAF4A")) + # Colores chulos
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

#Hierarchical clustering

#In order to start doing the hierarchical clustering, what we want to do is to normalize/standarize the data and
#also to remove all the categorical variables as well as the principal components calculated in the previous steps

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

wss <- sapply(1:10, function(k) {
  kmeans(datos_kmeans, centers = k, nstart = 25)$tot.withinss
})
wss

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters (k)", 
     ylab = "WSS (Within Sum of Squares)",
     main = "Elbow Method to choose K")

#Choose k looking at the elbow plot
k_fw <- 3
set.seed(123)
km_fw <- kmeans(scaled_data_fw, centers = k_fw, nstart = 25)
table(km_fw$cluster)



fviz_cluster(
  km_fw,
  data = scaled_data_fw,
  geom = c("point", "text"),
  repel = TRUE,
  show.clust.cent = TRUE,
  labelsize = 8.5
)
prepared_data_fw %>%
  mutate(cluster = km_fw$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

#####midfielders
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

wss <- sapply(1:10, function(k) {
  kmeans(datos_kmeans, centers = k, nstart = 25)$tot.withinss
})
wss

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters (k)", 
     ylab = "WSS (Within Sum of Squares)",
     main = "Elbow Method to choose K")

#Choose k looking at the elbow plot
k_mf <- 3
set.seed(123)
km_mf <- kmeans(scaled_data_mf, centers = k_mf, nstart = 25)
table(km_mf$cluster)



fviz_cluster(
  km_mf, data = scaled_data_mf,
  geom = c("point", "text"),
  repel = TRUE,
  show.clust.cent = TRUE,
  labelsize = 8.5
)
prepared_data_mf %>%
  mutate(cluster = km_mf$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

####defenders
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

wss <- sapply(1:10, function(k) {
  kmeans(datos_kmeans, centers = k, nstart = 25)$tot.withinss
})
wss

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters (k)", 
     ylab = "WSS (Within Sum of Squares)",
     main = "Elbow Method to choose K")

#Choose k looking at the elbow plot
k_df <- 3
set.seed(123)
km_df <- kmeans(scaled_data_df, centers = k_df, nstart = 25)
table(km_df$cluster)



fviz_cluster(
  km_df,
  data = scaled_data_df, 
  geom = c("point", "text"),
  repel = TRUE,
  show.clust.cent = TRUE,
  labelsize = 8.5
)
prepared_data_df %>%
  mutate(cluster = km_df$cluster) %>%
  group_by(cluster) %>%
  summarise(across(everything(), mean)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  print(width = Inf) #AVG. of each variable for each cluster, to see what defines each profile. 

#Once the data is normalized, we can start calculating the distance matrix, showing us the distance among every player
#as we are not dealing with discrete values, with continuous values in this case, we are going to use the euclidean 
#distance rather than any other



distance_matrix <- dist(scaled_data, method = "euclidean")

distance_matrix

#Now that everything is set, we start applying the hierarchical clustering algorithm

hierarchical_clustering <- hclust(distance_matrix, method = "complete")

hierarchical_clustering

#Once the algorithm finished, we can visualize its results wit a dendrogram

plot(hierarchical_clustering, hang = -1, main = "Dendrograma")

#As we can see in the plot, at the point where the distance to the next cluster is higher is clearly when there are
#3 clusters, between heights 10 and 15, so now we are going to cut the tree in that point, visualize it assign the clusters
#to the observations and also visualize these in another plot to see how had the groups formed

fviz_dend(hierarchical_clustering, k = 3, show_labels = FALSE)

#As we can clearly see, the majority of the FW players, have a pretty standard playing profile, however, there are some others
#That play differently and these are grouped in different clusters

clusters <- cutree(hierarchical_clustering, k = 3)

clustered_data <- cbind(prepared_data, cluster = clusters)





#In this plot, visualized in the 2 principal components, explaining nearly 50% of the variance, we can see that as said before, there
#is one big group, defining the "typical FW" while there are another 2 smaller groups showcasing these different player stereotypes.

#Oañdik bukau gabe hau baño gutxi faltadek, jugadorian izenak azaltzia nahidit batematek itekko goua bazekak ni baño lenuo
