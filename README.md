# MMD6020 – Diabète gestationnel

Projet pratique MMD6020 – Université de Montréal.

Analyse exploratoire des facteurs maternels associés au diabète gestationnel par régression logistique multivariée, LASSO et forêt aléatoire (Random Forest).

## Source des données

Les données proviennent du *Maternal Health Risk Assessment Dataset* (Mendeley Data, version 1) : https://data.mendeley.com/datasets/p5w98dvbbk/1

Le jeu de données initial n'est pas hébergé dans ce dépôt.

## Reproduction des analyses

1. Télécharger le fichier CSV original depuis Mendeley Data.
2. Télécharger et ouvrir le script [analyse_DG.R](analyse_DG.R) dans RStudio (R 4.1 ou version ultérieure).
3. Exécuter le script dans l'ordre, à partir d'une nouvelle session R. Lorsque la fenêtre de sélection de fichier s'ouvre (`file.choose()`), sélectionner le CSV téléchargé.
4. Les commandes d'installation des bibliothèques nécessaires figurent dans le script. Une connexion Internet est nécessaire pour les installer si elles ne sont pas déjà disponibles.

Le script comprend le nettoyage des données, les analyses descriptives, les trois modèles, la validation croisée et la comparaison des performances prédictives. Les figures exportées sont enregistrées dans le répertoire de travail de R.

Une graine aléatoire (`set.seed(123)`) est utilisée pour les étapes de validation et de modélisation concernées. De légères variations des résultats peuvent survenir selon les versions de R et des bibliothèques utilisées.
