## Projet d'analyse de données - ST-2200

Équipe 3 : Jérémy Tremblay, Xavier Leclerc, Charles-André Roux

Le dépôt contient l'ensemble du code ayant servi à effectuer une analyse
exploratoire et prédictive de la qualité du vin blanc. Il est à noter que nous 
avons utilisé Copilot afin de s'aider dans la conception des différents modèles 
(la fonction `train_model`).

## Utilisation

Pour reproduire l'analyse de données :

1. Exécuter `renv::restore()` dans la console R pour charger les dépendances
nécessaires
2. Sourcer le script `R/exploratory.R` pour reproduire les graphiques
de l'analyse exploratoire des données
2. Sourcer le script `R/models.R` pour reproduire l'entraînement des modèles
et la comparaison des performances

## Contenus de l'archive

### `data-raw/`

- `data-raw/winequality-(red|white).csv` : les données brutes téléchargées
depuis [UC Irvine](https://archive.ics.uci.edu/dataset/186/wine+quality)

- `data-raw/winequality.names` : une description du jeu de données fournies
avec les tableaux de données ci-dessus

- `import_data.R` : script qui traite les données brutes, les sépare en jeu
d'entraînement et de test et les enregistre dans le répertoire `data/` (ou qui
les charge si elles existent déjà)

- `import_acp.R` : script qui transforme les données traitées selon une ACP
calibrée sur les données d'entraînement et les enregistre dans le répertoire
`data/` (ou qui les charge si elles existent déjà)

### `data/`

- `white(_acp)?_(train|test).csv` : les données traitées, transformée en
coordonnées de l'ACP ou non, du jeu d'entraînement ou de test

### `R/`

- `acp_functions.R` : fonctions tirées du code fourni dans le cours qui sont
utilisées pour visualiser les résultats de l'ACP

- `calculate_metrics.R` : fonction utilisée dans `train_model` pour calculer
les mesures de performances selon la nature du modèle entraîné

- `exploratory.R` : script qui génère les graphiques et tableaux utilisés dans
l'analyse exploratoire des données

- `models.R` : script qui entraîne les modèles et compare leur performance

- `plot_functions.R` : fonctions auxiliaires qui facilitent la création de
graphiques

- `train_model.R` : fonction qui effectue l'entraînement d'un modèle de bout
en bout

### `images/`

- Les graphiques qui ont été utilisés dans l'affiche du projet
