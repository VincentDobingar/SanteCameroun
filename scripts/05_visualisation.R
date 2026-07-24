# ==============================================================
# ETAPE 6 : VISUALISATION
# ==============================================================
# Objectif : transformer les résultats de l'analyse business (étape 5)
# en graphiques clairs. Principes suivis :
#  - une couleur par job : magnitude = une teinte séquentielle (bleu,
#    plus foncé = valeur plus haute) ; identité (2 séries) = bleu/orange
#    (paire validée, lisible en daltonisme) ; jamais de couleur "au hasard"
#    par catégorie sur un metric unique.
#  - un seul axe, jamais de double axe.
#  - grille et axes discrets (gris clair), l'info est dans les barres/lignes.
#  - étiquettes de valeur directes plutôt qu'un axe qu'il faut lire au pixel près.

library(tidyverse)
library(scales)

dir.create("outputs", showWarnings = FALSE)

df <- read_csv("data/consultations_transformed.csv", show_col_types = FALSE) %>%
  mutate(mois = factor(mois, levels = c("Janvier","Février","Mars","Avril","Mai","Juin",
                                         "Juillet","Août","Septembre","Octobre","Novembre","Décembre")))

# --- Palette (issue du design system de référence, cf. skill dataviz) ---
bleu    <- "#2a78d6"   # séquentiel / série 1
orange  <- "#eb6834"   # série 2
encre_primaire   <- "#0b0b0b"
encre_secondaire <- "#52514e"
encre_muted      <- "#898781"
grille           <- "#e1e0d9"
axe_ligne        <- "#c3c2b7"

theme_sante <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = grille, linewidth = 0.3),
    axis.line.y = element_line(color = axe_ligne, linewidth = 0.3),
    axis.ticks = element_blank(),
    axis.text = element_text(color = encre_muted),
    axis.title = element_text(color = encre_secondaire),
    plot.title = element_text(color = encre_primaire, face = "bold", size = 13),
    plot.subtitle = element_text(color = encre_secondaire, size = 10),
    legend.position = "top",
    legend.title = element_blank()
  )

# ================================================================
# GRAPHIQUE 1 : Taux de rupture de stock par région
# (magnitude -> une seule teinte, plus foncé = taux plus élevé)
# ================================================================

g1_data <- df %>%
  mutate(region_affichage = replace_na(region, "Non renseigné")) %>%
  group_by(region_affichage) %>%
  summarise(taux = mean(rupture_stock)) %>%
  arrange(taux) %>%
  mutate(region_affichage = factor(region_affichage, levels = region_affichage))

g1 <- ggplot(g1_data, aes(x = taux, y = region_affichage, fill = taux)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = percent(taux, accuracy = 0.1)),
            hjust = -0.15, size = 3.4, color = encre_secondaire) +
  scale_fill_gradient(low = "#9ec5f4", high = "#184f95", guide = "none") +
  scale_x_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Taux de rupture de stock médicament par région",
    subtitle = "Moyenne nationale : 18,0 % — écart modéré entre régions",
    x = NULL, y = NULL
  ) +
  theme_sante

ggsave("outputs/01_rupture_stock_region.png", g1, width = 8, height = 5.5, dpi = 150)

# ================================================================
# GRAPHIQUE 2 : Top 10 centres avec le plus haut taux de rupture
# (le signal le plus fort de l'analyse -> graphique "titre" du rapport)
# ================================================================

g2_data <- df %>%
  group_by(facility_name) %>%
  summarise(n = n(), taux = mean(rupture_stock)) %>%
  filter(n >= 20) %>%
  arrange(desc(taux)) %>%
  slice_head(n = 10) %>%
  arrange(taux) %>%
  mutate(facility_name = factor(facility_name, levels = facility_name))

g2 <- ggplot(g2_data, aes(x = taux, y = facility_name, fill = taux)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = percent(taux, accuracy = 0.1)),
            hjust = -0.15, size = 3.4, color = encre_secondaire) +
  scale_fill_gradient(low = "#5598e7", high = "#0d366b", guide = "none") +
  scale_x_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Top 10 des centres les plus touchés par les ruptures de stock",
    subtitle = "Centres avec au moins 20 consultations sur l'année",
    x = NULL, y = NULL
  ) +
  theme_sante

ggsave("outputs/02_top10_centres_rupture.png", g2, width = 8.5, height = 5.5, dpi = 150)

# ================================================================
# GRAPHIQUE 3 : Coût moyen de traitement par diagnostic
# ================================================================

g3_data <- df %>%
  filter(!is.na(treatment_cost), !is.na(diagnosis)) %>%
  group_by(diagnosis) %>%
  summarise(cout_moyen = mean(treatment_cost)) %>%
  arrange(cout_moyen) %>%
  mutate(diagnosis = factor(diagnosis, levels = diagnosis))

g3 <- ggplot(g3_data, aes(x = cout_moyen, y = diagnosis, fill = cout_moyen)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = round(cout_moyen, 1)),
            hjust = -0.4, size = 3.4, color = encre_secondaire) +
  scale_fill_gradient(low = "#9ec5f4", high = "#184f95", guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.35))) +
  labs(
    title = "Coût moyen de traitement par diagnostic",
    subtitle = "Le diabète et la tuberculose coûtent 3 à 4x plus cher que la diarrhée",
    x = NULL, y = NULL
  ) +
  theme_sante

ggsave("outputs/03_cout_par_diagnostic.png", g3, width = 8, height = 5.5, dpi = 150)

# ================================================================
# GRAPHIQUE 4 : Evolution mensuelle transmissible vs non-transmissible
# (identité, 2 séries -> paire bleu/orange, étiquette directe en fin de ligne)
# ================================================================

g4_data <- df %>%
  filter(!is.na(categorie_diagnostic)) %>%
  count(mois, categorie_diagnostic)

g4 <- ggplot(g4_data, aes(x = mois, y = n, color = categorie_diagnostic,
                          group = categorie_diagnostic)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c("Transmissible" = bleu,
                                 "Non-transmissible / nutritionnel" = orange)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Consultations transmissibles vs non-transmissibles par mois",
    subtitle = "Répartition stable sur l'année : pas de saisonnalité marquée",
    x = NULL, y = "Nombre de consultations"
  ) +
  theme_sante +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("outputs/04_evolution_mensuelle_diagnostic.png", g4, width = 9, height = 5.5, dpi = 150)

# ================================================================
# GRAPHIQUE 5 : Part de patients sans assurance par région
# ================================================================

g5_data <- df %>%
  mutate(region_affichage = replace_na(region, "Non renseigné")) %>%
  group_by(region_affichage) %>%
  summarise(taux = mean(sans_assurance, na.rm = TRUE)) %>%
  arrange(taux) %>%
  mutate(region_affichage = factor(region_affichage, levels = region_affichage))

g5 <- ggplot(g5_data, aes(x = taux, y = region_affichage, fill = taux)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = percent(taux, accuracy = 0.1)),
            hjust = -0.15, size = 3.4, color = encre_secondaire) +
  scale_fill_gradient(low = "#9ec5f4", high = "#184f95", guide = "none") +
  scale_x_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Part des patients sans assurance par région",
    subtitle = "Moyenne nationale : 64,9 % — écart faible entre régions",
    x = NULL, y = NULL
  ) +
  theme_sante

ggsave("outputs/05_sans_assurance_region.png", g5, width = 8, height = 5.5, dpi = 150)

# ================================================================
# GRAPHIQUE 6 : Répartition par tranche d'âge et genre
# (identité, 2 séries -> paire bleu/orange, barres groupées)
# ================================================================

g6_data <- df %>%
  filter(!is.na(tranche_age), gender %in% c("Male", "Female")) %>%
  mutate(tranche_age = factor(tranche_age, levels = c("0-4 ans","5-14 ans","15-24 ans",
                                                       "25-44 ans","45-64 ans","65 ans et +"))) %>%
  count(tranche_age, gender)

g6 <- ggplot(g6_data, aes(x = tranche_age, y = n, fill = gender)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("Male" = bleu, "Female" = orange),
                     labels = c("Male" = "Homme", "Female" = "Femme")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Consultations par tranche d'âge et genre",
    subtitle = "La tranche 25-44 ans concentre le plus de consultations",
    x = NULL, y = "Nombre de consultations"
  ) +
  theme_sante

ggsave("outputs/06_age_genre.png", g6, width = 8.5, height = 5.5, dpi = 150)

cat("✅ 6 graphiques exportés dans outputs/\n")
