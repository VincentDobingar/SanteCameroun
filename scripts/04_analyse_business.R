# ==============================================================
# ETAPE 5 : ANALYSE BUSINESS
# ==============================================================
# Objectif : répondre aux questions métier avec le dataset nettoyé et
# transformé. On utilise les colonnes "_affichage" pour le regroupement
# catégoriel (NA -> "Non renseigné" explicite, plus transparent qu'un
# NA qui disparaît silencieusement d'un group_by), et les colonnes
# numériques d'origine avec na.rm = TRUE pour les calculs.

library(tidyverse)
library(scales)

df <- read_csv("data/consultations_transformed.csv", show_col_types = FALSE) %>%
  mutate(mois = factor(mois, levels = c("Janvier","Février","Mars","Avril","Mai","Juin",
                                         "Juillet","Août","Septembre","Octobre","Novembre","Décembre")),
         tranche_age = factor(tranche_age, levels = c("0-4 ans","5-14 ans","15-24 ans",
                                                       "25-44 ans","45-64 ans","65 ans et +")))

sep_titre <- function(txt) cat("\n==================== ", txt, " ====================\n")

# ================================================================
# CATEGORIE 1 : ACCES AUX SOINS & EQUITE
# ================================================================

sep_titre("Q1. Part des patients sans assurance, globale et par région")

df %>%
  summarise(pct_sans_assurance = mean(sans_assurance, na.rm = TRUE)) %>%
  mutate(pct_sans_assurance = percent(pct_sans_assurance, accuracy = 0.1)) %>%
  print()

df %>%
  group_by(region_affichage) %>%
  summarise(
    n = n(),
    pct_sans_assurance = percent(mean(sans_assurance, na.rm = TRUE), accuracy = 0.1)
  ) %>%
  arrange(desc(pct_sans_assurance)) %>%
  print(n = Inf)

sep_titre("Q2. Répartition des consultations par région (régions sous-représentées ?)")

df %>%
  count(region_affichage, sort = TRUE) %>%
  mutate(pct = percent(n / sum(n), accuracy = 0.1)) %>%
  print(n = Inf)

sep_titre("Q3. Répartition par tranche d'âge et par genre")

df %>%
  count(tranche_age, gender_affichage) %>%
  pivot_wider(names_from = gender_affichage, values_from = n, values_fill = 0) %>%
  print(n = Inf)

# ================================================================
# CATEGORIE 2 : RUPTURES DE STOCK
# ================================================================

sep_titre("Q4. Taux de rupture de stock global, par région et par centre")

df %>%
  summarise(taux_rupture = percent(mean(rupture_stock), accuracy = 0.1)) %>%
  print()

df %>%
  group_by(region_affichage) %>%
  summarise(n = n(), taux_rupture = percent(mean(rupture_stock), accuracy = 0.1)) %>%
  arrange(desc(taux_rupture)) %>%
  print(n = Inf)

cat("\n-- Top 10 centres les plus touchés (min. 20 consultations) --\n")
df %>%
  group_by(facility_name) %>%
  summarise(n = n(), taux_rupture = mean(rupture_stock)) %>%
  filter(n >= 20) %>%
  arrange(desc(taux_rupture)) %>%
  mutate(taux_rupture = percent(taux_rupture, accuracy = 0.1)) %>%
  slice_head(n = 10) %>%
  print()

sep_titre("Q5. Taux de rupture de stock par diagnostic")

df %>%
  group_by(diagnosis_affichage) %>%
  summarise(n = n(), taux_rupture = percent(mean(rupture_stock), accuracy = 0.1)) %>%
  arrange(desc(taux_rupture)) %>%
  print(n = Inf)

# ================================================================
# CATEGORIE 3 : COUTS
# ================================================================

sep_titre("Q6. Coût moyen / médian de traitement par diagnostic")

df %>%
  filter(!is.na(treatment_cost)) %>%
  group_by(diagnosis_affichage) %>%
  summarise(
    n = n(),
    cout_moyen = round(mean(treatment_cost), 2),
    cout_median = round(median(treatment_cost), 2)
  ) %>%
  arrange(desc(cout_moyen)) %>%
  print(n = Inf)

sep_titre("Q7. Coût de traitement selon le statut d'assurance")

df %>%
  filter(!is.na(treatment_cost)) %>%
  group_by(insurance_affichage) %>%
  summarise(
    n = n(),
    cout_moyen = round(mean(treatment_cost), 2),
    cout_median = round(median(treatment_cost), 2)
  ) %>%
  print(n = Inf)

sep_titre("Q8. Coût moyen par type de consultation")

df %>%
  filter(!is.na(treatment_cost)) %>%
  group_by(consultation_type) %>%
  summarise(
    n = n(),
    cout_moyen = round(mean(treatment_cost), 2),
    cout_median = round(median(treatment_cost), 2)
  ) %>%
  arrange(desc(cout_moyen)) %>%
  print(n = Inf)

# ================================================================
# CATEGORIE 4 : SANTE PUBLIQUE
# ================================================================

sep_titre("Q9. Maladies transmissibles vs non-transmissibles : répartition globale et par mois")

df %>%
  filter(!is.na(categorie_diagnostic)) %>%
  count(categorie_diagnostic) %>%
  mutate(pct = percent(n / sum(n), accuracy = 0.1)) %>%
  print()

cat("\n-- Evolution mensuelle --\n")
df %>%
  filter(!is.na(categorie_diagnostic)) %>%
  count(mois, categorie_diagnostic) %>%
  pivot_wider(names_from = categorie_diagnostic, values_from = n, values_fill = 0) %>%
  print(n = Inf)

sep_titre("Q10. Diagnostic le plus fréquent par région")

df %>%
  filter(!is.na(diagnosis)) %>%
  count(region_affichage, diagnosis) %>%
  group_by(region_affichage) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  arrange(desc(n)) %>%
  print(n = Inf)

# ================================================================
# CATEGORIE 5 : OPERATIONNEL / ACTIVITE
# ================================================================

sep_titre("Q11. Volume de consultations par mois et par jour de semaine")

df %>% count(mois) %>% print(n = Inf)
df %>% count(jour_semaine) %>% print(n = Inf)

sep_titre("Q12. Centres de santé avec le plus haut volume de consultations")

df %>%
  count(facility_name, sort = TRUE) %>%
  slice_head(n = 10) %>%
  print()

cat("\n✅ Analyse business terminée.\n")
