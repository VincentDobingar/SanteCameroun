# Analyse des consultations de santé — Cameroun

Analyse de données (R) sur les consultations de santé au Cameroun en 2025 : accès aux soins, ruptures de stock de médicaments, coûts de traitement et couverture d'assurance. Le projet couvre tout le pipeline, de l'import des données brutes jusqu'à un dashboard interactif Shiny et une présentation destinée à la Direction.

## Contexte

Le jeu de données (10 068 consultations, 10 régions du Cameroun, année 2025) contient des problèmes typiques de données terrain : doublons, catégories mal orthographiées, valeurs manquantes et aberrantes. Le projet nettoie ces données, les enrichit, puis répond à des questions métier concrètes :

- Quelle est la part de patients sans assurance santé, globalement et par région ?
- Quel est le taux de rupture de stock de médicaments, et où se concentre-t-il ?
- Comment le coût des traitements varie-t-il selon le diagnostic ?
- Quelles tendances se dégagent par âge, genre et période ?

## Structure du projet

```
SanteCameroun/
├── app.R                        # Dashboard interactif Shiny
├── data/
│   ├── consultations_raw.csv           # Données brutes
│   ├── consultations_clean.csv         # Données nettoyées (étape 3)
│   └── consultations_transformed.csv   # Données enrichies (étape 4)
├── scripts/
│   ├── 01_import_exploration.R         # Import + exploration initiale
│   ├── 02_cleaning.R                   # Nettoyage (doublons, catégories, valeurs aberrantes)
│   ├── 03_transformation.R             # Variables dérivées (tranches d'âge, dates, etc.)
│   ├── 04_analyse_business.R           # Réponses aux questions métier
│   ├── 05_visualisation.R              # Graphiques (ggplot2)
│   ├── 06_statistiques_descriptives.R  # Statistiques univariées
│   ├── 07_rapport.Rmd                  # Rapport HTML complet
│   └── 08_presentation_direction.Rmd   # Synthèse PowerPoint pour la Direction
├── templates/
│   └── reference-base.pptx     # Thème PowerPoint utilisé par le rapport de synthèse
└── outputs/                     # Graphiques (.png), rapport (.html), présentation (.pptx/.pdf)
```

## Dictionnaire de données

Colonnes du fichier `consultations_raw.csv` :

| Colonne | Description |
|---|---|
| `patient_id` | Identifiant unique du patient |
| `consultation_date` | Date de la consultation |
| `region` / `district` | Localisation géographique |
| `facility_name` | Nom de l'établissement de santé |
| `patient_age` | Âge du patient |
| `gender` | Genre du patient |
| `diagnosis` | Diagnostic posé |
| `treatment_cost` | Coût du traitement |
| `medication_available` | Disponibilité du médicament prescrit (rupture de stock ou non) |
| `consultation_type` | Type de consultation |
| `insurance_status` | Statut d'assurance santé |

## Pipeline d'analyse

Chaque script du dossier `scripts/` correspond à une étape et se lance indépendamment depuis la racine du projet :

1. **Import & exploration** — chargement des données brutes, diagnostic des problèmes (valeurs manquantes, doublons, incohérences).
2. **Nettoyage** — harmonisation des catégories, suppression des doublons, traitement des valeurs aberrantes.
3. **Transformation** — création de variables dérivées (tranches d'âge, mois, trimestre, jour de semaine, catégories de diagnostic).
4. **Analyse business** — calculs répondant aux questions métier (accès aux soins, ruptures de stock, coûts).
5. **Visualisation** — génération des graphiques exportés dans `outputs/`.
6. **Statistiques descriptives** — résumés univariés des variables clés (tendance centrale, dispersion, asymétrie).
7. **Rapport** (`07_rapport.Rmd`) — rapport HTML complet, généré avec R Markdown.
8. **Présentation Direction** (`08_presentation_direction.Rmd`) — synthèse PowerPoint des résultats clés, basée sur le thème `templates/reference-base.pptx`.

## Dashboard interactif

Un dashboard Shiny (`app.R`) permet d'explorer les données de façon dynamique, avec filtres par période, région, diagnostic et type de consultation.

```r
shiny::runApp(".")
```

## Prérequis

R (>= 4.1) avec les packages suivants :

```r
install.packages(c(
  "tidyverse", "janitor", "skimr", "lubridate", "scales",
  "shiny", "DT", "knitr", "htmltools", "rmarkdown"
))
```

La génération de la présentation PowerPoint (`08_presentation_direction.Rmd`) nécessite en plus le package `rmarkdown` avec le moteur Pandoc (fourni avec RStudio).

## Reproduire l'analyse

Depuis la racine du projet, exécuter les scripts dans l'ordre :

```r
source("scripts/01_import_exploration.R")
source("scripts/02_cleaning.R")
source("scripts/03_transformation.R")
source("scripts/04_analyse_business.R")
source("scripts/05_visualisation.R")
source("scripts/06_statistiques_descriptives.R")
rmarkdown::render("scripts/07_rapport.Rmd")
rmarkdown::render("scripts/08_presentation_direction.Rmd")
```

Les résultats (graphiques, rapport, présentation) sont générés dans le dossier `outputs/`.

## Résultats clés

- **18,0 %** de taux de rupture de stock de médicaments — signal le plus fort de l'analyse, très concentré sur certains centres (jusqu'à 32,8 % à Ebolowa) plutôt que réparti par région.
- **64,9 %** des patients n'ont pas d'assurance santé, de façon homogène sur tout le territoire — un enjeu national plutôt que régional.
- Coût moyen de traitement : **17,4** (devise locale), variable selon le diagnostic.

## Aperçu visuel

Graphiques générés par `scripts/05_visualisation.R` et `scripts/06_statistiques_descriptives.R` (dossier `outputs/`).

### Accès aux soins & ruptures de stock

| | |
|---|---|
| ![Taux de rupture de stock par région](outputs/01_rupture_stock_region.png) | ![Top 10 des centres avec le plus de ruptures](outputs/02_top10_centres_rupture.png) |
| ![Part des patients sans assurance par région](outputs/05_sans_assurance_region.png) | ![Répartition par âge et genre](outputs/06_age_genre.png) |

### Coûts de traitement

| | |
|---|---|
| ![Coût moyen par diagnostic](outputs/03_cout_par_diagnostic.png) | ![Distribution du coût des traitements](outputs/08_distribution_cout.png) |
| ![Coût par diagnostic (boxplot)](outputs/09_boxplot_cout_diagnostic.png) | ![Distribution des âges](outputs/07_distribution_age.png) |

### Évolution temporelle

![Évolution mensuelle des consultations par diagnostic](outputs/04_evolution_mensuelle_diagnostic.png)
