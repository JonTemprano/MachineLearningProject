library(tidyverse)
library(factoextra)

data <- read.csv("data.csv")

filtered_data = data %>%
  filter(league %in% c("FRA-Ligue 1", "ESP-La Liga", "ENG-Premier League")) %>% 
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
  ss_wasFouled, fouls_p90
  ) %>%
  filter(pos != "GK")

#filter just 3 out of top 5 leagues, so that we can reduce amount of instances.
#these give us enough variation in players and styles, and we have a dataset with a manageable size.
#we select just the variables related to the actual identification and performance in real life, and 
#take away the variables related to the FIFA video game, considering that they do not contribute to our analysis


#For this specific analysis, we will only take into account outfield players (Goalkeepers not included), therefore,
#the variables selected will be related to outfield aspects, excluding variables such as saves or goals prevented.
#Similarly, we do not want data or insights to be altered by players with low or no contribution to its team. 
#Therefore, we remove those who have less than 900 minutes played during the season.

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


cleaned_data <- filtered_data %>%
  rename_with(~ sub("^[a-z]{2}_", "", .x))

colnames(cleaned_data)[colnames(cleaned_data) == "p90"] = "xa_p90"
colnames(cleaned_data)[colnames(cleaned_data) == "chain_p90"] = "xg_chain_p90"
#el filtrado quitaba los valores xg y xa, que aportan información crucial a la variable en cuestión.
#dejar así o cambiar la parte de filtrado para eliminar en específico los prefijos 'us, ss, fb' en vez d tirar d sub.

variables <- colnames(cleaned_data)

variables

#Eliminate the prefixes related with the source of the concrete statistic obtained

cleaned_data <- cleaned_data %>%
  mutate(
    gls_p90 = gls / playing_time_min * 90,
    ast_p90 = ast / playing_time_min * 90,
    bigChancesCreated_p90 = bigChancesCreated / playing_time_min * 90,
    bigChancesMissed_p90 = bigChancesMissed / playing_time_min * 90,
    accurateOppositionHalfPasses_p90 = accurateOppositionHalfPasses / playing_time_min * 90,
    accurateFinalThirdPasses_p90 = accurateFinalThirdPasses / playing_time_min * 90,
    successfulDribbles_p90 = successfulDribbles / playing_time_min * 90,
    clearances_p90 = clearances / playing_time_min * 90,
    blockedShots_p90 = blockedShots / playing_time_min * 90,
    ballRecovery_p90 = ballRecovery / playing_time_min * 90,
    dribbledPast_p90 = dribbledPast / playing_time_min * 90,
    possessionWonAttThird_p90 = possessionWonAttThird / playing_time_min * 90,
    possessionLost_p90 = possessionLost / playing_time_min * 90,
    touches_p90 = touches / playing_time_min * 90,
    wasFouled_p90 = wasFouled / playing_time_min * 90
  )

cleaned_data <- cleaned_data %>%
  select(-gls, -ast, -bigChancesCreated, -bigChancesMissed,
         -accurateOppositionHalfPasses, -accurateFinalThirdPasses,
         -successfulDribbles, -clearances, -blockedShots,
         -ballRecovery, -dribbledPast, -possessionWonAttThird,
         -possessionLost, -touches, -wasFouled)

# Here we convert cumulative statistics (which takes the aggregate, and not proportional values)
# into per 90 minute values, so that the performances can be compared without having to take into account 
# the minutes played. Hence, after creating the per90 variables, we take away the original ones (avoid redundancy0)

performance_vars <- c(
  "sot_pct", "g_sh", "xg_p90", "xa_p90", "xg_chain_p90",
  "shots_p90", "key_passes_p90", "g_minus_xg", "xg_buildup",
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

filtered_data %>%
  group_by(player) %>%
  filter(n() > 1, n_distinct(age) > 1) %>%
  select(player, team, league, age, playing_time_min)

cleaned_data <- cleaned_data %>%
  mutate(original_min = playing_time_min) %>%
  group_by(player, born) %>%
  summarise(
    team = paste(unique(team), collapse = ", "),
    league = paste(unique(league), collapse = ", "),
    pos = last(pos),
    age = first(age),
    playing_time_min = sum(original_min),
    playing_time_mp = sum(playing_time_mp),
    across(
      all_of(performance_vars),
      ~ weighted.mean(.x, w = original_min, na.rm = TRUE)
    ),
    .groups = "drop"
  ) 

#As the dataset takes a whole season, there is the possibility for a player to change clubs during it. 
#Originally, the dataset has a row for each player-club instance, which resulted in some players appearing in 
#two separate rows (for example, Angel Gomes, who played for Marseille and Wolves during the 25/26 season.)
#These players had some of the statistics kept equal for both instances, but some others changed across clubs.
#Therefore, it is necessary to combine those. The statistics are combined by the minutes played at each club.
#For example, if a player has played 1000 minutes in club A, and 2000 in club B, the statistics for club B
#will have double the weight. 
#As for the clubs, both are saved (same with the leagues), in order to keep as much information as possible, 
#and due to the fact that it is not detrimental to our analysis.


cleaned_data = cleaned_data %>% filter(playing_time_min>=900)
#We wanted to filter players with more than 900 minutes so that we can analyse contrasted performance,
#not stats biased by short playing time (a player who has scored a goal in the only game they have played, f.ex.)
#however, we needed to solve the multiple-club dilemma so as not to lose data (had we filtered earlier, 
#a player with 500 minutes in club A and 500 minutes in club B wouldn't be considered, even if the aggregate
#minute count exceeds our threshold of 900).



#Observing NA values
sum(!complete.cases(cleaned_data))
nrow(na.omit(cleaned_data))

cleaned_data %>%
  filter(if_any(everything(), is.na)) %>%
  select(player, team, pos) %>% print(n=73)

players_most_na <- cleaned_data %>%
  mutate(NA_count = rowSums(is.na(across(everything())))) %>%
  arrange(desc(NA_count)) %>% filter(NA_count>0) %>% select(player, team, pos, NA_count)

#We see that we have four groups of players with NA values. Players with 2, 7, 21 and 28 variables. 
#78 out of 901 players have NA values in the selected variables, for whom the half of them (39/78) 
#have either 21 or 28 NA's, accounting for at least the half of the total variables. 
#As an artificial imputation (setting values at 0, using average mean for position...) would alter the 
#reality for these specific cases, and considering that the sample for these is relatively small
#(39/901 accounts for 4% of the dataset), we decide to eliminate those ones from the analysis.

cleaned_data <- cleaned_data %>%
  filter(rowSums(is.na(across(all_of(performance_vars)))) < 21)


colSums(is.na(cleaned_data[performance_vars])) %>% .[.>0]
#With this command, we see which are the variables with NA's. 

cleaned_data <- cleaned_data %>%
  group_by(pos) %>%
  mutate(
    sot_pct = if_else(is.na(sot_pct), mean(sot_pct, na.rm = TRUE), sot_pct),
    g_sh = if_else(is.na(g_sh), mean(g_sh, na.rm = TRUE), g_sh),
    xg_p90 = if_else(is.na(xg_p90), mean(xg_p90, na.rm = TRUE), xg_p90),
    xa_p90 = if_else(is.na(xa_p90), mean(xa_p90, na.rm = TRUE), xa_p90),
    xg_chain_p90 = if_else(is.na(xg_chain_p90), mean(xg_chain_p90, na.rm = TRUE), xg_chain_p90),
    shots_p90 = if_else(is.na(shots_p90), mean(shots_p90, na.rm = TRUE), shots_p90),
    key_passes_p90 = if_else(is.na(key_passes_p90), mean(key_passes_p90, na.rm = TRUE), key_passes_p90),
    xg_buildup = if_else(is.na(xg_buildup), mean(xg_buildup, na.rm = TRUE), xg_buildup),
    g_minus_xg = if_else(is.na(g_minus_xg), mean(g_minus_xg, na.rm = TRUE), g_minus_xg)
  ) %>%
  ungroup()

#We replaced the NA values with the mean value for the players' position (if a striker's xg_p90 value is 
#missing, it will be replaced with the average striker's xg_p90 value, instead of taking the mean xg_p90 for
#the whole dataset). That way, we can keep as many players as possible without introducing variables that 
#could distort our analysis.

#otra opción aquí es directamente quitar todo aquel jugador que tenga un valor NA. nos dejaría con 823 jugadores
#o algo así. vamos viendo sobre la marcha, de mientras dejo esta opción. 

sum(!complete.cases(cleaned_data[performance_vars]))
#We check that we have taken out every single NA value

#Prueba Iker

cleaned_data %>% filter(player %in% c("Nicolás González", "David López"))

## Los dos Nicolas Gonzales tienen los mismo valooes en xG/xA/shots, supongo datasetak nahasteatik.


cleaned_data <- cleaned_data %>%
  mutate(
    tackles_won_p90 = if_else(is.infinite(tackles_won_p90), NA, tackles_won_p90)
  )
#after trying to compute PCA for the first time, we found an error, in which tackles_won_p90 had an infinite value.
#therefore, we needed to take it away.

cleaned_data <- cleaned_data %>%
  group_by(pos) %>%
  mutate(
    tackles_won_p90 = if_else(
      is.na(tackles_won_p90),
      mean(tackles_won_p90, na.rm = TRUE),
      tackles_won_p90
    )
  ) %>%
  ungroup()

#we computed the same method as before, first setting the infinite value to NA so that we could take it away.
scaled_data = scale(cleaned_data[performance_vars])
#we need to standardize the variables, given that they are in different scales. in this case, the previously 
#identified `performance_vars` are the ones affected by this, the numeric variables which we are going to use 
#for subsequent analysis.

sum(is.na(scaled_data))
#now, after scaling, we prove that we have no NA's.



pca = prcomp(scaled_data, center = FALSE, scale. = FALSE)
summary(pca)


library(ggplot2)
#grafico del pca para ver si un defensa juega estadísticamente como un defensa y un delantero como un delantero, o si cada uno hace hace datos distintos
datos_pca <- as.data.frame(pca$x[, 1:2])
datos_pca$pos <- cleaned_data$pos

ggplot(datos_pca, aes(x = PC1, y = PC2, color = pos)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(title = "Players by PC1 and PC2", 
       x = "PC1 (Offensive vs Defensive)", 
       y = "PC2 (Creation vs Finishing)") +
  theme_minimal()
#------explicacion grafo----
#vemos q is q diferencia claramente los defensas verdes (comportamientos defensivos (abajo derecha)) y los delanteros rojos(medio izquierda)
#los centrocampistas estan por todos lados, porq hacen un poco cada uno a su bola, unos mas defensibos otros mas ofensivos ---- Ser MF no determina tu estilo de juego
#en Y (PC2), se ven tipos distintos de jugadores, aunq sean de la misma posicion tienen perfiles algo distintos (unos creacion otros finalizacion)
#------------------------

#While traditional positions give us a good starting point, the heavy overlap between players shows that position labels alone are not enough. 
#Therefore, the logical next step is to use K-Means clustering to discover the actual playing styles in the data, without telling the algorithm their positions in advance.


datos_kmeans <- as.data.frame(pca$x[, 1:9])
set.seed(123)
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
    title = "Perfiles de jugadores identificados por K-Means (k=3)",
    subtitle = "El algoritmo agrupa a los jugadores por estilo de juego, no por posición",
    x = "PC1: Eje Defensivo-Ofensivo",
    y = "PC2: Eje Creación-Finalización"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

cleaned_data %>%
  group_by(cluster) %>%
  summarise(
    across(c(gls_p90, ast_p90, xg_p90, interceptions_p90, tackles_won_p90, accuratePassesPercentage), mean)
  )

#Hierarchical clustering

#In order to start doing the hierarchical clustering, what we want to do is to normalize/standarize the data and
#also to remove all the categorical variables as well as the principal components calculated in the previous steps

#Hau berez asuntua izangouan posiziyo bakoitzeko itia baño añbeste codigo errepikatzeko FWna iteit da esangoiazue

prepared_data <- cleaned_data %>% 
  filter(pos == "FW") %>% 
  #filter(str_detect(pos, "FW")) %>%
  select(where(is.numeric), -born, -age, -PC1, -PC2)

scaled_data <- scale(prepared_data)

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

fviz_cluster(list(data = clustered_data, cluster = clusters), ellipse.type = "convex", repel = TRUE, show.clust.cent = TRUE)

#In this plot, visualized in the 2 principal components, explaining nearly 40% of the variance, we can see that as said before, there
#is one big group, defining the "typical FW" while there are another 2 smaller groups showcasing these different player stereotypes.

#Oañdik bukau gabe hau baño gutxi faltadek, jugadorian izenak azaltzia nahidit batematek itekko goua bazekak ni baño lenuo
