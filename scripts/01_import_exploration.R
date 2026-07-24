# ==============================================================
# ETAPE 1 : IMPORT
# ETAPE 2 : EXPLORATION
# ==============================================================
# Objectif : charger le dataset brut et comprendre ce qu'il contient
# AVANT de le modifier. On ne nettoie rien ici, on observe seulement.

library(tidyverse)  # dplyr, readr, ggplot2, etc.
library(janitor)    # nettoyage de noms de colonnes, tabulations rapides
library(skimr)      # résumé statistique riche

# --- 1. IMPORT ---------------------------------------------------

df <- read_csv("data/consultations_raw.csv", show_col_types = FALSE)

# --- 2. EXPLORATION -----------------------------------------------

# Dimensions : combien de lignes (consultations) et de colonnes (variables) ?
dim(df)

# Aperçu des premières lignes
glimpse(df)

# Résumé complet : types, valeurs manquantes, distributions
skim(df)

# --- Recherche ciblée des problèmes annoncés dans le brief ---------

# Valeurs manquantes par colonne
colSums(is.na(df))

# Doublons (lignes strictement identiques)
sum(duplicated(df))

# Doublons sur l'identifiant patient (même patient, plusieurs lignes)
df %>% count(patient_id) %>% filter(n > 1) %>% nrow()

# Catégories incohérentes : variantes d'orthographe, casse, espaces
df %>% count(region, sort = TRUE)
df %>% count(gender, sort = TRUE)
df %>% count(diagnosis, sort = TRUE)
df %>% count(consultation_type, sort = TRUE)
df %>% count(medication_available, sort = TRUE)
df %>% count(insurance_status, sort = TRUE)

# Dates suspectes (futures, absurdement anciennes, ou mal formatées)
range(df$consultation_date, na.rm = TRUE)

# Ages suspects (négatifs, ou irréalistes)
summary(df$patient_age)

# Coûts suspects (négatifs, à zéro, ou extrêmes)
summary(df$treatment_cost)
