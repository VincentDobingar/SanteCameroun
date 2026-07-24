# ==============================================================
# ETAPE 7 : STATISTIQUES DESCRIPTIVES
# ==============================================================
# Objectif : résumer les variables clés (tendance centrale, dispersion,
# distribution) pour bien comprendre les données avant de les présenter
# dans un dashboard. Ce n'est pas de la répétition de l'étape 5 (analyse
# business) : là on répondait à des questions métier ciblées, ici on
# caractérise chaque variable en tant que telle (forme, dispersion).

library(tidyverse)
library(scales)

dir.create("outputs", showWarnings = FALSE)

df <- read_csv("data/consultations_transformed.csv", show_col_types = FALSE)

sep_titre <- function(txt) cat("\n==================== ", txt, " ====================\n")

# --- Fonction utilitaire : statistiques univariées complètes ---------

stats_univariees <- function(x, nom) {
  x <- x[!is.na(x)]
  tibble(
    variable = nom,
    n            = length(x),
    moyenne      = round(mean(x), 2),
    mediane      = round(median(x), 2),
    ecart_type   = round(sd(x), 2),
    variance     = round(var(x), 2),
    min          = round(min(x), 2),
    q1           = round(quantile(x, 0.25), 2),
    q3           = round(quantile(x, 0.75), 2),
    max          = round(max(x), 2),
    asymetrie    = round((moyenne - mediane) / ecart_type, 3)  # >0 = étalée à droite
  )
}

# ================================================================
# 1. AGE DES PATIENTS
# ================================================================

sep_titre("Statistiques descriptives : patient_age")

stats_age <- stats_univariees(df$patient_age, "patient_age")
print(stats_age)
cat("Interprétation : asymétrie proche de 0 -> distribution assez symétrique.\n")

g_age <- ggplot(df %>% filter(!is.na(patient_age)), aes(x = patient_age)) +
  geom_histogram(binwidth = 5, fill = "#2a78d6", color = "white", linewidth = 0.2) +
  geom_vline(xintercept = median(df$patient_age, na.rm = TRUE),
             linetype = "dashed", color = "#eb6834", linewidth = 0.8) +
  annotate("text", x = median(df$patient_age, na.rm = TRUE) + 3, y = Inf,
           label = "Médiane", vjust = 2, color = "#eb6834", size = 3.5) +
  labs(title = "Distribution de l'âge des patients",
       subtitle = paste0("Moyenne = ", stats_age$moyenne, " ans | Médiane = ", stats_age$mediane, " ans"),
       x = "Âge (années)", y = "Nombre de consultations") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

ggsave("outputs/07_distribution_age.png", g_age, width = 8, height = 5, dpi = 150)

# ================================================================
# 2. COUT DE TRAITEMENT
# ================================================================

sep_titre("Statistiques descriptives : treatment_cost")

stats_cout <- stats_univariees(df$treatment_cost, "treatment_cost")
print(stats_cout)
cat("Interprétation : moyenne > médiane -> distribution étalée à droite\n")
cat("(quelques traitements chers tirent la moyenne vers le haut).\n")

g_cout <- ggplot(df %>% filter(!is.na(treatment_cost)), aes(x = treatment_cost)) +
  geom_histogram(binwidth = 2, fill = "#2a78d6", color = "white", linewidth = 0.2) +
  geom_vline(xintercept = median(df$treatment_cost, na.rm = TRUE),
             linetype = "dashed", color = "#eb6834", linewidth = 0.8) +
  annotate("text", x = median(df$treatment_cost, na.rm = TRUE) + 5, y = Inf,
           label = "Médiane", vjust = 2, color = "#eb6834", size = 3.5) +
  labs(title = "Distribution du coût de traitement",
       subtitle = paste0("Moyenne = ", stats_cout$moyenne, " | Médiane = ", stats_cout$mediane,
                          " -> distribution asymétrique à droite"),
       x = "Coût de traitement", y = "Nombre de consultations") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

ggsave("outputs/08_distribution_cout.png", g_cout, width = 8, height = 5, dpi = 150)

# Boxplot par diagnostic : montre dispersion + valeurs extrêmes par groupe
g_box <- ggplot(df %>% filter(!is.na(treatment_cost), !is.na(diagnosis)),
                 aes(x = reorder(diagnosis, treatment_cost, median), y = treatment_cost)) +
  geom_boxplot(fill = "#2a78d6", alpha = 0.6, outlier.color = "#eb6834", outlier.size = 1.2) +
  coord_flip() +
  labs(title = "Dispersion du coût de traitement par diagnostic",
       subtitle = "La boîte montre Q1-médiane-Q3 ; les points oranges sont des valeurs extrêmes",
       x = NULL, y = "Coût de traitement") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

ggsave("outputs/09_boxplot_cout_diagnostic.png", g_box, width = 8, height = 5.5, dpi = 150)

# ================================================================
# 3. VARIABLES CATEGORIELLES : MODE (valeur la plus fréquente)
# ================================================================

sep_titre("Mode des variables catégorielles clés")

mode_cat <- function(x, nom) {
  x <- x[!is.na(x)]
  t <- table(x)
  tibble(variable = nom, mode = names(which.max(t)),
         frequence = max(t), pct = round(max(t) / length(x) * 100, 1))
}

bind_rows(
  mode_cat(df$region, "region"),
  mode_cat(df$gender, "gender"),
  mode_cat(df$diagnosis, "diagnosis"),
  mode_cat(df$consultation_type, "consultation_type"),
  mode_cat(df$insurance_status, "insurance_status")
) %>% print()

# ================================================================
# 4. TABLE RECAPITULATIVE FINALE
# ================================================================

sep_titre("Récapitulatif des deux variables numériques")

bind_rows(stats_age, stats_cout) %>% print(width = Inf)

cat("\n✅ Statistiques descriptives calculées, 3 graphiques exportés dans outputs/\n")
