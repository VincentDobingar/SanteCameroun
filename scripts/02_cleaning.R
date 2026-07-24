# ==============================================================
# ETAPE 3 : DATA CLEANING
# ==============================================================
# Objectif : partir du dataset brut et produire un dataset FIABLE.
# Règle d'or : chaque décision de nettoyage doit être justifiée et
# documentée (pas de "je supprime au hasard").

library(tidyverse)
library(janitor)
library(lubridate)

df <- read_csv("data/consultations_raw.csv", show_col_types = FALSE) %>%
  clean_names()  # au cas où les noms de colonnes changent un jour

n_depart <- nrow(df)

# --- 1. DEDUPLICATION ---------------------------------------------

# 1a. Lignes strictement identiques (même patient, même consultation,
#     dupliquée par erreur d'import) -> on n'en garde qu'une.
df <- df %>% distinct()

# 1b. Même patient_id mais des consultations différentes (dates,
#     diagnostics différents) : légitime, un patient peut consulter
#     plusieurs fois. On ne garde ce comme "doublon problème" que si
#     TOUT le reste est identique sauf l'ID -> déjà couvert par distinct().
#     On vérifie qu'il ne reste plus de doublons stricts.
stopifnot(sum(duplicated(df)) == 0)

# --- 2. HARMONISATION DES CATEGORIES -------------------------------

# On a repéré (script 01) des variantes de casse/orthographe.
# On normalise : trim + minuscule, puis on mappe vers un libellé canonique.

df <- df %>%
  mutate(
    region_clean = region %>% str_trim() %>% str_to_lower(),
    gender_clean = gender %>% str_trim() %>% str_to_lower()
  )

region_map <- c(
  "littoral"   = "Littoral",
  "sud-ouest"  = "Sud-Ouest",
  "sud ouest"  = "Sud-Ouest",
  "sw"         = "Sud-Ouest",
  "centre"     = "Centre",
  "center"     = "Centre",
  "ctr"        = "Centre",
  "adamaoua"   = "Adamaoua",
  "extrême-nord" = "Extrême-Nord",
  "sud"        = "Sud",
  "est"        = "Est",
  "ouest"      = "Ouest",
  "nord-ouest" = "Nord-Ouest",
  "nord"       = "Nord"
)

gender_map <- c(
  "male"     = "Male",
  "m"        = "Male",
  "masculin" = "Male",
  "female"   = "Female",
  "f"        = "Female",
  "feminin"  = "Female"
)

df <- df %>%
  mutate(
    region = unname(region_map[region_clean]),
    gender = unname(gender_map[gender_clean])
  ) %>%
  select(-region_clean, -gender_clean)

# --- 3. TYPES : DATES ----------------------------------------------

# consultation_date mélange deux formats texte : "AAAA-MM-JJ" (ISO) et
# "JJ/MM/AAAA". On essaie l'ISO d'abord, puis on comble les échecs avec
# le format JJ/MM/AAAA (confirmé par des jours > 12, ex. "13/01/2025").
df <- df %>%
  mutate(
    consultation_date = coalesce(
      ymd(consultation_date, quiet = TRUE),
      dmy(consultation_date, quiet = TRUE)
    )
  )

# --- 4. VALEURS ABERRANTES -----------------------------------------

# Age : un âge négatif ou > 120 ans est impossible -> on le passe en NA
# (on garde la ligne : le reste des infos de la consultation est valide)
df <- df %>%
  mutate(patient_age = if_else(patient_age < 0 | patient_age > 120, NA_real_, patient_age))

# Coût de traitement : négatif = incohérent. On fixe aussi un seuil haut
# raisonnable (99e percentile des valeurs "normales") pour couper les
# valeurs extrêmes type saisie erronée (ex: 50000 pour une consultation).
seuil_haut_cout <- 200  # au-delà, une consultation de centre de santé de base
                        # n'a pas de sens dans ce contexte -> valeur aberrante
df <- df %>%
  mutate(treatment_cost = if_else(treatment_cost < 0 | treatment_cost > seuil_haut_cout,
                                   NA_real_, treatment_cost))

# --- 5. VERIFICATION FINALE -----------------------------------------

cat("Lignes au départ :", n_depart, "\n")
cat("Lignes après dédoublonnage :", nrow(df), "\n")
cat("Régions distinctes après nettoyage :", n_distinct(df$region, na.rm = TRUE), "\n")
cat("Genres distincts après nettoyage :", n_distinct(df$gender, na.rm = TRUE), "\n")
cat("Ages hors plage restants :", sum(df$patient_age < 0 | df$patient_age > 120, na.rm = TRUE), "\n")
cat("Coûts hors plage restants :", sum(df$treatment_cost < 0, na.rm = TRUE), "\n")
cat("Dates non parsées :", sum(is.na(df$consultation_date)), "\n")
cat("Plage de dates :", format(min(df$consultation_date, na.rm = TRUE)), "->", format(max(df$consultation_date, na.rm = TRUE)), "\n")

colSums(is.na(df))

# --- 6. EXPORT DU DATASET NETTOYE ------------------------------------

write_csv(df, "data/consultations_clean.csv")
cat("\n✅ Dataset nettoyé exporté vers data/consultations_clean.csv\n")
