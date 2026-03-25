# Application Shiny d'analyse de donnees

Ce depot contient une application `Shiny` ecrite en R pour charger une base de donnees, analyser sa qualite, explorer ses variables et tester un modele simple de prediction.

L'application a ete pensee pour servir de point de depart rapide pour :

- analyser une base `CSV`, `TSV`, `XLS/XLSX` ou `RDS`
- afficher un audit de qualite des donnees
- produire des visualisations exploratoires
- tester une regression ou une classification binaire
- proposer des pistes d'amelioration et d'autres solutions analytiques

## Fonctionnalites

- Import de donnees via l'interface
- Jeu de donnees par defaut si aucun fichier n'est charge
- Apercu tabulaire des donnees
- Profil de la base : lignes, colonnes, doublons, valeurs manquantes
- Resume numerique et categoriel
- Graphiques exploratoires configurables
- Matrice de correlation pour les variables numeriques
- Modele predictif simple :
  - regression lineaire pour une cible numerique
  - classification logistique pour une cible binaire
- Formulaire de prediction manuelle
- Recommandations automatiques selon la structure de la base

## Fichiers du projet

- [app.R](C:/Users/bakir/Desktop/Application%20R/app.R) : application Shiny complete

## Prerequis

- R installe sur la machine
- Idealement RStudio pour lancer facilement l'application
- Connexion Internet au premier lancement si certains packages doivent etre installes

Packages utilises :

- `shiny`
- `DT`
- `ggplot2`
- `readxl` pour lire les fichiers Excel

Note : le script installe automatiquement `shiny`, `DT` et `ggplot2` s'ils sont absents. Pour `Excel`, il faut pouvoir utiliser `readxl`.

## Installation

Clonez le depot :

```bash
git clone <url-du-depot>
cd "Application R"
```

Si besoin, installez manuellement les packages :

```r
install.packages(c("shiny", "DT", "ggplot2", "readxl"))
```

## Execution

### Depuis RStudio

1. Ouvrir [app.R](C:/Users/bakir/Desktop/Application%20R/app.R)
2. Cliquer sur `Run App`

### Depuis la console R

```r
shiny::runApp("C:/Users/bakir/Desktop/Application R")
```

### En chargeant tout le script

```r
source("C:/Users/bakir/Desktop/Application R/app.R", encoding = "UTF-8")
```

## Utilisation

1. Lancer l'application
2. Importer une base ou utiliser le jeu d'exemple
3. Consulter l'onglet `Vue d'ensemble`
4. Explorer les graphiques dans `Exploration`
5. Choisir une variable cible et des predicteurs
6. Lire les performances du modele dans `Modelisation`
7. Tester une prediction manuelle
8. Consulter les recommandations automatiques

## Formats de donnees pris en charge

- `.csv`
- `.txt`
- `.tsv`
- `.xls`
- `.xlsx`
- `.rds`

## Modelisation incluse

L'application propose une modelisation simple, utile pour une premiere analyse :

- `Regression` si la variable cible est numerique
- `Classification binaire` si la variable cible contient 2 classes

Les metriques affichees dependent du type de modele :

- Regression : `RMSE`, `MAE`, `R2`
- Classification : `Accuracy`, `Precision`, `Recall`

## Idees d'amelioration

Le projet peut etre etendu avec :

- `randomForest`
- `xgboost`
- validation croisee
- selection automatique de variables
- clustering
- ACP
- analyse temporelle
- export PDF ou HTML avec `Quarto` / `R Markdown`
- API de prediction avec `plumber`

## Git

Exemple de cycle simple :

```bash
git status
git add app.R README.md
git commit -m "Ajout de l'application Shiny et du README"
git push
```

## Limites actuelles

- La modelisation avancee n'est pas encore integree
- La validation croisee n'est pas encore implemente
- Certaines bases complexes peuvent necessiter un pretraitement specifique
- Les fichiers Excel necessitent `readxl`

## Auteur

Projet initialise dans le cadre d'une application R / Shiny d'analyse de donnees.
