# ==============================================================
# ETAPE 4 : TRANSFORMATION
# ==============================================================
# Objectif : à partir du dataset propre, créer les variables dont on
# aura besoin pour répondre aux questions métier (étape 5) et pour
# les graphiques (étape 6). On ne nettoie plus rien ici : on enrichit.

library(tidyverse)
library(lubridate)

df <- read_csv("data/consultations_clean.csv", show_col_types = FALSE)

# --- 1. VARIABLES TEMPORELLES ---------------------------------------
# Pour analyser des tendances (par mois, par trimestre, par jour de semaine)
# Note : on nomme les mois/jours "à la main" plutôt que de dépendre d'une
# locale système (fr_FR n'est pas garantie disponible, en particulier sous
# Windows où les noms de locale sont différents de Linux/Mac).

noms_mois <- c("Janvier", "Février", "Mars", "Avril", "Mai", "Juin",
               "Juillet", "Août", "Septembre", "Octobre", "Novembre", "Décembre")
noms_jours <- c("Dimanche", "Lundi", "Mardi", "Mercredi", "Jeudi", "Vendredi", "Samedi")

df <- df %>%
  mutate(
    annee          = year(consultation_date),
    mois           = factor(noms_mois[month(consultation_date)], levels = noms_mois),
    trimestre      = quarter(consultation_date),
    jour_semaine   = factor(noms_jours[wday(consultation_date)], levels = noms_jours)
  )

# --- 2. TRANCHES D'AGE -----------------------------------------------
# Découpage épidémiologique classique : utile pour cibler des programmes
# (ex : vaccination enfants, dépistage diabète chez les 45+)

df <- df %>%
  mutate(
    tranche_age = case_when(
      is.na(patient_age)          ~ NA_character_,
      patient_age < 5             ~ "0-4 ans",
      patient_age < 15            ~ "5-14 ans",
      patient_age < 25            ~ "15-24 ans",
      patient_age < 45            ~ "25-44 ans",
      patient_age < 65            ~ "45-64 ans",
      TRUE                        ~ "65 ans et +"
    ),
    tranche_age = factor(tranche_age,
      levels = c("0-4 ans", "5-14 ans", "15-24 ans", "25-44 ans", "45-64 ans", "65 ans et +"))
  )

# --- 3. CATEGORIE DE DIAGNOSTIC --------------------------------------
# Regroupement métier : maladies transmissibles (infectieuses, prioritaires
# pour la santé publique) vs maladies non-transmissibles/nutritionnelles
# (suivi chronique, prévention).

diagnostic_transmissibles <- c("Paludisme", "Tuberculose", "Typhoïde",
                                "Infection Respiratoire", "Diarrhée")
diagnostic_non_transmissibles <- c("Anémie", "Malnutrition", "Diabète", "Hypertension")

df <- df %>%
  mutate(
    categorie_diagnostic = case_when(
      diagnosis %in% diagnostic_transmissibles     ~ "Transmissible",
      diagnosis %in% diagnostic_non_transmissibles ~ "Non-transmissible / nutritionnel",
      TRUE                                          ~ NA_character_
    )
  )

# --- 4. INDICATEURS BINAIRES -----------------------------------------

df <- df %>%
  mutate(
    rupture_stock = medication_available == "Stockout",
    sans_assurance = insurance_status == "Uninsured"
  )

# --- 5. VERSIONS "AFFICHAGE" DES CATEGORIES INCOMPLETES --------------
# Pour les graphiques/tableaux, un NA silencieux est trompeur : on crée
# des versions dédiées à l'affichage où NA devient une vraie catégorie
# "Non renseigné". Les colonnes d'origine restent en NA pour les calculs
# statistiques (une moyenne ne doit jamais inclure "Non renseigné").

df <- df %>%
  mutate(
    region_affichage    = replace_na(region, "Non renseigné"),
    gender_affichage     = replace_na(gender, "Non renseigné"),
    diagnosis_affichage  = replace_na(diagnosis, "Non renseigné"),
    insurance_affichage  = replace_na(insurance_status, "Non renseigné")
  )

# --- 6. VERIFICATION --------------------------------------------------

glimpse(df)
df %>% count(tranche_age)
df %>% count(categorie_diagnostic)
df %>% count(rupture_stock)
df %>% count(mois)

# --- 7. EXPORT ----------------------------------------------------------

write_csv(df, "data/consultations_transformed.csv")
cat("\n✅ Dataset transformé exporté vers data/consultations_transformed.csv\n")
