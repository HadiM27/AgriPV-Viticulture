# ============================================================
# 0. INSTALLATION ET CHARGEMENT DES PACKAGES
# ============================================================

install.packages(c(
  "tidyverse", "readr", "readxl", "data.table",
  "dplyr", "tidyr", "stringr", "ggplot2",
  "car", "psych", "factoextra", "corrplot" ,"randomForest"
))


library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(car)
library(psych)
library(factoextra)
library(corrplot)


# ============================================================
# 1. IMPORTATION ET NETTOYAGE DES DONNÉES
# ============================================================

# Importation du premier fichier
data1 <- read.csv("tmy-2014.csv", skip = 2)

# Nettoyage
data1 <- na.omit(data1)   # supprimer les valeurs manquantes
data1 <- unique(data1)    # supprimer les doublons

# Importation du deuxième fichier
data2 <- read_csv("tmy-2022.csv", skip = 2)

# Nettoyage
data2 <- na.omit(data2)
data2 <- unique(data2)

# Harmoniser les noms de colonnes
names(data2) <- names(data1)

# Fusion des deux bases
data3 <- rbind(data1, data2)

# Création de la variable Datetime
data3$Datetime <- as.POSIXct(
  paste(data3$Year, data3$Month, data3$Day, data3$Hour, data3$Minute),
  format = "%Y %m %d %H %M"
)

# Vérification
str(data3)
head(data3)


# ============================================================
# 2. CRÉATION DE LA VARIABLE SAISON
# ============================================================

data3$Season <- ifelse(
  data3$Month %in% c(12, 1, 2), "Winter",
  ifelse(
    data3$Month %in% c(3, 4, 5), "Spring",
    ifelse(data3$Month %in% c(6, 7, 8), "Summer", "Autumn")
  )
)

table(data3$Season)

# ============================================================
# 3. PRÉPARATION DES DONNÉES POUR L’ACP
# ============================================================

# Retirer les variables temporelles et qualitatives
data_pca <- data3[, !names(data3) %in% c(
  "Year", "Month", "Day", "Hour", "Minute", "Datetime", "Season"
)]

# Vérification
str(data_pca)
head(data_pca)

# Standardisation
data_scaled <- scale(data_pca)


# ============================================================
# 4. ANALYSE EN COMPOSANTES PRINCIPALES (ACP)
# ============================================================

my_pca <- prcomp(data_scaled, center = TRUE, scale. = TRUE, retx = TRUE)

# Loadings
head(my_pca$rotation[, 1:4])

# Scores
head(my_pca$x[, 1:4])

# Variance expliquée
my_pca.var <- my_pca$sdev^2
propve <- my_pca.var / sum(my_pca.var)
propve_pct <- propve * 100
cumsum(propve)


# ============================================================
# 5. SCREE PLOT
# ============================================================

seuil <- 0.02
propve_filtered <- propve[propve > seuil]
pcs <- 1:length(propve_filtered)

plot(
  pcs, propve_filtered, type = "n",
  xlab = "Composante principale",
  ylab = "Variance expliquée",
  ylim = c(0, max(propve_filtered) + 0.05),
  main = "Scree plot de l’ACP"
)

for (i in pcs) {
  rect(
    xleft = i - 0.2, ybottom = 0,
    xright = i + 0.2, ytop = propve_filtered[i],
    col = "skyblue", border = "white"
  )
}

lines(pcs, propve_filtered, type = "b", pch = 19, col = "darkblue", lwd = 2)

text(
  x = pcs, y = propve_filtered,
  labels = round(propve_filtered, 2),
  pos = 3, col = "red", cex = 0.8
)


# ============================================================
# 6. CONTRIBUTION DES VARIABLES À PC1 ET PC2
# ============================================================

var_contrib <- my_pca$rotation^2
var_contrib_pct <- 100 * var_contrib / colSums(var_contrib)

# PC1
var_pc1_sorted <- sort(var_contrib_pct[, 1], decreasing = TRUE)

barplot(
  var_pc1_sorted,
  las = 2,
  col = "steelblue",
  main = "Contribution des variables à PC1",
  ylab = "Contribution (%)",
  cex.names = 0.7
)

# PC2
var_pc2_sorted <- sort(var_contrib_pct[, 2], decreasing = TRUE)

barplot(
  var_pc2_sorted,
  las = 2,
  col = "steelblue",
  main = "Contribution des variables à PC2",
  ylab = "Contribution (%)",
  cex.names = 0.7

)


# ============================================================
# 7. CERCLE DE CORRÉLATION
# ============================================================
library(factoextra)
fviz_pca_var(
  my_pca,
  axes = c(1, 2),
  col.var = "contrib",
  gradient.cols = c("blue", "yellow", "red"),
  repel = TRUE,
  title = "Cercle de corrélation des variables (PC1 et PC2)"
)

# Corrélations variables - composantes
pc_correlation <- sweep(my_pca$rotation, 2, my_pca$sdev, FUN = "*")
pc_correlation[, 1:2]

# ============================================================
# 8. BIPLOT ACP
# ============================================================

fviz_pca_biplot(
  my_pca,
  repel = TRUE,
  col.var = "#2E9FDF",
  col.ind = "#696969",
  title = "Biplot ACP",
  geom.ind = "point",
  select.ind = list(contrib = 500)
) +
  theme_minimal()


# ============================================================
# 9. MATRICE DE CORRÉLATION
# ============================================================

cor_matrix <- cor(data_pca, use = "complete.obs")
round(cor_matrix, 2)
library(corrplot)
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  tl.col = "black",
  tl.cex = 0.7,
  addCoef.col = "black",
  number.cex = 0.4,
  col = colorRampPalette(c("blue", "white", "red"))(200)
)


# ============================================================
# 10. AJOUT DES SCORES PC1 ET PC2 À LA BASE
# ============================================================

data3$PC1 <- my_pca$x[, 1]
data3$PC2 <- my_pca$x[, 2]


# ============================================================
# 11. BOXPLOTS PAR SAISON
# ============================================================

# PC1
ggplot(data3, aes(x = Season, y = PC1, fill = Season)) +
  geom_boxplot() +
  labs(
    title = "Scores de PC1 par saison",
    x = "Saison",
    y = "PC1"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# PC2
ggplot(data3, aes(x = Season, y = PC2, fill = Season)) +
  geom_boxplot() +
  labs(
    title = "Scores de PC2 par saison",
    x = "Saison",
    y = "PC2"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


# ============================================================
# 12. CORRÉLATION DES VARIABLES AVEC GHI
# ============================================================

cor_matrix <- cor(data_pca, use = "complete.obs")
cor_ghi <- cor_matrix[, "GHI"]

# enlever GHI lui-même
cor_ghi <- cor_ghi[names(cor_ghi) != "GHI"]

# data frame
cor_df <- data.frame(
  Variable = names(cor_ghi),
  Correlation = cor_ghi
)

# tri
cor_df <- cor_df[order(cor_df$Correlation, decreasing = TRUE), ]

# afficher les valeurs triées
print(cor_df)

# graphique
ggplot(cor_df, aes(x = reorder(Variable, Correlation), y = Correlation)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Corrélation des variables avec GHI",
    x = "Variables",
    y = "Coefficient de corrélation"
  ) +
  theme_minimal()


# ============================================================
# 13. NUAGE DE POINTS PC1 VS PC2 PAR SAISON
# ============================================================

set.seed(123)
data_sample <- data3[sample(nrow(data3), 4000), ]

ggplot(data_sample, aes(x = PC1, y = PC2, color = Season)) +
  geom_point(alpha = 0.7, size = 0.8) +
  stat_ellipse(
    aes(group = Season),
    level = 0.95,
    linewidth = 1,
    linetype = "solid"
  ) +
  labs(
    title = "Nuage de points PC1 vs PC2 par saison à Mulhouse, France",
    x = "PC1",
    y = "PC2"
  ) +
  theme_minimal() +
  scale_color_manual(values = c(
    "Winter" = "#1f78b4",
    "Spring" = "#33a02c",
    "Summer" = "#e31a1c",
    "Autumn" = "#ff7f00"
  )) +
  theme(
    legend.position = "right",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10)
  )


# ============================================================
# 14. NUAGE DE POINTS PC1 VS PC2 EN FONCTION DU TEMPS
# ============================================================

set.seed(123)
data_sample <- data3[sample(nrow(data3), 4000), ]

ggplot(data_sample, aes(x = PC1, y = PC2, color = Datetime)) +
  geom_point(alpha = 0.7, size = 1) +
  labs(
    title = "Nuage de points PC1 vs PC2 en fonction du temps",
    x = "PC1",
    y = "PC2",
    color = "Date et Heure"
  ) +
  theme_minimal() +
  scale_color_gradient(low = "blue", high = "red") +
  theme(
    legend.position = "right",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10)
  )
#============================================================
#15. TEST : PEUT-ON REGROUPER LES SAISONS ?
# Hypothèse : Spring + Autumn = Transitional
# ============================================================

#15.1. Création du groupe de saisons
data3$SeasonGroup <- ifelse(
  data3$Season %in% c("Spring", "Autumn"),
  "Transitional",
  data3$Season
)

table(data3$SeasonGroup)


# 15.2. ANOVA : comparaison des moyennes de GHI entre groupes

anova_group <- aov(GHI ~ SeasonGroup, data = data3)
summary(anova_group)

# Test de Tukey sur les saisons regroupées
TukeyHSD(anova_group)


# 15.3. ANOVA : comparaison des 4 saisons originales

anova_season <- aov(GHI ~ Season, data = data3)
summary(anova_season)

# Test de Tukey sur les 4 saisons
TukeyHSD(anova_season)



# 15.4. COMPARAISON DES MODÈLES


# Modèle avec 4 saisons
model_4s <- lm(GHI ~ Season, data = data3)

# Modèle avec saisons regroupées
model_group <- lm(GHI ~ SeasonGroup, data = data3)

# Comparaison AIC
AIC(model_4s, model_group)

# Comparaison R²
summary(model_4s)$r.squared
summary(model_group)$r.squared



# 15.5. TEST STATISTIQUE ENTRE LES DEUX MODÈLES


anova(model_group, model_4s)

# ============================================================
# 16. MODÈLES DE RÉGRESSION LINÉAIRE
# ============================================================

# Modèle réduit
model1 <- lm(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Cloud.Type + Dew.Point,
  data = data3
)

summary(model1)

# Modèle complet
model2 <- lm(GHI ~ . - DNI - DHI, data = data_pca)

summary(model2)

# Comparaison AIC
AIC(model1, model2)

GHI_pred <- predict(model1)

# ============================================================
# 17. VALIDATION TRAIN / TEST
# ============================================================

# supprimer anciennes colonnes si elles existent
data_pca$pred_pca  <- NULL
data_pca$pred_full <- NULL
data_pca$res_pca   <- NULL
data_pca$res_full  <- NULL

set.seed(42)

# séparation apprentissage / test
train_idx <- sample(1:nrow(data_pca), 0.8 * nrow(data_pca))
train <- data_pca[train_idx, ]
test  <- data_pca[-train_idx, ]

# modèle réduit entraîné sur train
m_pca_train <- lm(
  GHI ~ Clearsky.GHI + Solar.Zenith.Angle +
    Relative.Humidity + Cloud.Type +
    Dew.Point + Temperature,
  data = train
)

# modèle complet entraîné sur train
m_full_train <- lm(GHI ~ . - DNI - DHI, data = train)

# prédictions sur test
pred_pca_test  <- predict(m_pca_train, newdata = test)
pred_full_test <- predict(m_full_train, newdata = test)

# RMSE test
rmse_pca_test  <- sqrt(mean((test$GHI - pred_pca_test)^2, na.rm = TRUE))
rmse_full_test <- sqrt(mean((test$GHI - pred_full_test)^2, na.rm = TRUE))

cat("RMSE modèle réduit (test) :", round(rmse_pca_test, 2), "\n")
cat("RMSE modèle complet (test):", round(rmse_full_test, 2), "\n")


# ============================================================
# 18. TABLEAU FINAL DE COMPARAISON DES MODÈLES
# ============================================================

final_table <- data.frame(
  Model = c("Modèle réduit", "Modèle complet"),
  R2_train = round(c(
    summary(m_pca_train)$r.squared,
    summary(m_full_train)$r.squared
  ), 4),
  RMSE_train = round(c(
    sqrt(mean(residuals(m_pca_train)^2)),
    sqrt(mean(residuals(m_full_train)^2))
  ), 2),
  RMSE_test = round(c(
    rmse_pca_test,
    rmse_full_test
  ), 2)
)

print(final_table)

# ============================================================
#19 MODÈLE LINÉAIRE SUR TOUTES LES DONNÉES
# ============================================================

model_all <- lm(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Cloud.Type + Dew.Point,
  data = data3
)

# ============================================================
# PRÉDICTIONS SUR TOUTES LES DONNÉES
# ============================================================

GHI_pred_all <- predict(model_all, newdata = data3)

# DATAFRAME POUR LE PLOT
plot_df_all <- data.frame(
  GHI_obs = data3$GHI,
  GHI_pred = GHI_pred_all
)

# ============================================================
# PLOT OBSERVÉ VS PRÉDIT (ALL DATA)
# ============================================================

ggplot(plot_df_all, aes(x = GHI_obs, y = GHI_pred)) +
  geom_point(color = "#2c7fb8", alpha = 0.35, size = 1.2) +
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "#d7191c",
    linetype = "dashed",
    linewidth = 1.2
  ) +
  labs(
    title = "Observed vs Predicted GHI (reduced model linear)",
    x = "GHI observed",
    y = "GHI predicted"
  ) +
  theme_minimal(base_size = 13)

# ============================================================
# INDICATEURS
# ============================================================
# R²
summary(model_all)$r.squared

# RMSE
rmse_all <- sqrt(mean((data3$GHI - GHI_pred_all)^2, na.rm = TRUE))
rmse_all

# MAE
mae_all <- mean(abs(data3$GHI - GHI_pred_all), na.rm = TRUE)
mae_all
# ============================================================
#20 MODÈLE LINÉAIRE SUR TRAIN FIGURE
# ============================================================

model1 <- lm(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Cloud.Type + Dew.Point,
  data = train
)

#PRÉDICTIONS SUR TEST

GHI_pred_test <- predict(model1, newdata = test)

#DATAFRAME POUR LE PLOT

plot_df <- data.frame(
  GHI_obs = test$GHI,
  GHI_pred = GHI_pred_test
)

#PLOT : GHI OBSERVÉ VS PRÉDIT SUR TEST
set.seed(42)
library(ggplot2)

ggplot(plot_df, aes(x = GHI_obs, y = GHI_pred)) +
  geom_point(color = "#2c7fb8", alpha = 0.4, size = 1.5) +
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "#d7191c",
    linetype = "dashed",
    linewidth = 1.2
  ) +
  labs(
    title = "Observed vs Predicted GHI (Test 20%)",
    x = "GHI observed",
    y = "GHI predicted"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
summary(model1)$r.squared
rmse_dt <- sqrt(mean((test$GHI - GHI_pred_test)^2, na.rm = TRUE))
rmse_dt

maeln=mean(abs(test$GHI - GHI_pred_test))
maeln
# ============================================================
#20 RANDOM FOREST SUR TRAIN FIGURE 
# ============================================================

library(randomForest)

model_rf <- randomForest(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Dew.Point + Cloud.Type,
  data = train,
  ntree = 100
)
plot(model_rf)
pred_rf <- predict(model_rf, newdata = test)
#training time 
start <- Sys.time()

model_rf <- randomForest(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Dew.Point + Cloud.Type,
  data = train,
  ntree = 100
)

end <- Sys.time()

end - start

library(ggplot2)

ggplot(test, aes(x = GHI, y = pred_rf)) +
  geom_point(color = "#1b9e77", alpha = 0.4) +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Random Forest: Observed vs Predicted",
       x = "Observed GHI",
       y = "Predicted GHI") +
  theme_minimal()
#RSQUARED
cor(test$GHI , pred_rf)^2
maerf=mean(abs(test$GHI - pred_rf))
maerf
rmse_rf <- sqrt(mean((test$GHI - pred_rf)^2, na.rm = TRUE))
rmse_rf
# ============================================================
# 21. DECISION TREE SUR TRAIN
# ============================================================

install.packages("rpart")
install.packages("rpart.plot")

library(rpart)
library(rpart.plot)
library(ggplot2)

# Modèle Decision Tree
model_dt <- rpart(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Dew.Point + Cloud.Type,
  data = train,
  method = "anova"
)

# Voir le résumé
summary(model_dt)

# Visualiser l'arbre
rpart.plot(
  model_dt,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Decision Tree pour la prédiction du GHI"
)

# ============================================================
# PRÉDICTIONS SUR TEST
# ============================================================

pred_dt <- predict(model_dt, newdata = test)

# ============================================================
# R²
# ============================================================

R2_dt <- 1 - sum((test$GHI - pred_dt)^2) /
  sum((test$GHI - mean(test$GHI))^2)

R2_dt

# ou approximation simple
cor(test$GHI, pred_dt)^2
maedt=mean(abs(test$GHI - pred_dt))
maedt

rmse_dt <- sqrt(mean((test$GHI - pred_dt)^2, na.rm = TRUE))
rmse_dt
# ============================================================
# PLOT OBSERVÉ VS PRÉDIT
# ============================================================

ggplot(test, aes(x = GHI, y = pred_dt)) +
  geom_point(color = "#ff7f00", alpha = 0.4) +
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Decision Tree: Observed vs Predicted",
    x = "Observed GHI",
    y = "Predicted GHI"
  ) +
  theme_minimal()

# ============================================================
# 22. XGBOOST SUR TRAIN
# ============================================================

install.packages("xgboost")
library(xgboost)
library(ggplot2)

# ============================================================
# 1. PRÉPARER LES DONNÉES
# XGBoost demande une matrice numérique
# ============================================================

x_train <- model.matrix(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Dew.Point + Cloud.Type,
  data = train
)[, -1]

y_train <- train$GHI

x_test <- model.matrix(
  GHI ~ Temperature + Clearsky.GHI + Relative.Humidity +
    Solar.Zenith.Angle + Dew.Point + Cloud.Type,
  data = test
)[, -1]

y_test <- test$GHI

# ============================================================
# 2. MODÈLE XGBOOST
# ============================================================
model_xgb <- xgboost(
  data = x_train,
  label = y_train,
  nrounds = 100,
  objective = "reg:squarederror",
  max_depth = 6,
  eta = 0.1,
  verbose = 0
)

#training time 

start_time <- Sys.time()

model_xgb <- xgboost(
  data = x_train,
  label = y_train,
  nrounds = 100,
  objective = "reg:squarederror",
  max_depth = 6,
  eta = 0.1,
  verbose = 0
)

end_time <- Sys.time()

end_time - start_time

# ============================================================
# 3. PRÉDICTIONS SUR TEST
# ============================================================

pred_xgb <- predict(model_xgb, newdata = x_test)

# ============================================================
# 4. RMSE
# ============================================================

rmse_xgb <- sqrt(mean((y_test - pred_xgb)^2, na.rm = TRUE))
rmse_xgb

# ============================================================
# 5. R²
# ============================================================

R2_xgb <- 1 - sum((y_test - pred_xgb)^2) /
  sum((y_test - mean(y_test))^2)

R2_xgb
maexgb=mean(abs(test$GHI - pred_xgb))
maexgb

rmse_xgb<- sqrt(mean((test$GHI - pred_xgb)^2, na.rm = TRUE))
rmse_xgb
# ============================================================
# 6. PLOT OBSERVÉ VS PRÉDIT
# ============================================================

plot_xgb <- data.frame(
  GHI_obs = y_test,
  GHI_pred = pred_xgb
)

ggplot(plot_xgb, aes(x = GHI_obs, y = GHI_pred)) +
  geom_point(color = "#7570b3", alpha = 0.4) +
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "XGBoost: Observed vs Predicted",
    x = "Observed GHI",
    y = "Predicted GHI"
  ) + theme_minimal()




































