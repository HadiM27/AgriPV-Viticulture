Analyse et prédiction du rayonnement solaire (GHI) à Mulhouse, France

Ce projet analyse des données météorologiques de type Typical Meteorological Year (TMY) pour Mulhouse (2014 et 2022). Il combine une analyse en composantes principales (ACP), des tests statistiques sur les saisons et plusieurs modèles de prédiction du GHI (Global Horizontal Irradiance, l'irradiance solaire globale horizontale).

Contenu du dépôt
.
├── analyse_ghi.R      # Script R complet (analyse + modèles)
├── tmy-2014.csv       # Données météo TMY 2014
├── tmy-2022.csv       # Données météo TMY 2022
└── README.md




Données
Fichier	Description
tmy-2014.csv	Données horaires TMY pour l'année 2014
tmy-2022.csv	Données horaires TMY pour l'année 2022
Les deux fichiers ont 2 lignes d'en-tête de métadonnées avant les noms de colonnes (d'où skip = 2 à la lecture).
Variables utilisées : GHI, DNI, DHI, Clearsky GHI, Temperature, Relative Humidity, Dew Point, Solar Zenith Angle, Cloud Type, ainsi que les variables temporelles (Year, Month, Day, Hour, Minute).
Les valeurs manquantes et les doublons sont supprimés, puis les deux fichiers sont fusionnés.
Méthodologie

Le script analyse_ghi.R est organisé en sections numérotées :

Import et nettoyage : lecture des CSV, suppression des NA et doublons, fusion, création de la variable Datetime.
Variable saison : Winter / Spring / Summer / Autumn à partir du mois.
ACP : standardisation, variance expliquée, scree plot, contributions des variables à PC1 et PC2, cercle de corrélation, biplot.
Corrélations : matrice de corrélation globale et corrélation de chaque variable avec le GHI.
Visualisation par saison et dans le temps : boxplots des scores PC1/PC2, nuages de points PC1 vs PC2 colorés par saison et par date.
Regroupement des saisons : test de l'hypothèse Spring + Autumn = Transitional (ANOVA, Tukey, comparaison AIC et R², test entre modèles emboîtés).
Régression linéaire : modèle réduit (Temperature, Clearsky.GHI, Relative.Humidity, Solar.Zenith.Angle, Cloud.Type, Dew.Point) comparé au modèle complet, avec validation train/test (80 % / 20 %).
Modèles de machine learning : Random Forest, arbre de décision (rpart) et XGBoost, évalués sur le jeu de test avec R², RMSE et MAE.
Prérequis
R (version 4.x recommandée)
Packages R :
r
install.packages(c(
  "tidyverse", "readr", "readxl", "data.table",
  "dplyr", "tidyr", "stringr", "ggplot2",
  "car", "psych", "factoextra", "corrplot",
  "randomForest", "rpart", "rpart.plot", "xgboost"
))
