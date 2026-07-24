# ==============================================================
# ETAPE 8 : DASHBOARD (Shiny)
# ==============================================================
# Dashboard interactif : filtres (période, région, diagnostic, type de
# consultation) + indicateurs clés + les graphiques des étapes 6 et 7,
# recalculés dynamiquement sur les données filtrées.
#
# Lancer avec : shiny::runApp(".")  (depuis le dossier du projet)

library(shiny)
library(tidyverse)
library(DT)
library(scales)

# --- Données ----------------------------------------------------------

df <- read_csv("data/consultations_transformed.csv", show_col_types = FALSE) %>%
  mutate(
    mois = factor(mois, levels = c("Janvier","Février","Mars","Avril","Mai","Juin",
                                    "Juillet","Août","Septembre","Octobre","Novembre","Décembre")),
    tranche_age = factor(tranche_age, levels = c("0-4 ans","5-14 ans","15-24 ans",
                                                  "25-44 ans","45-64 ans","65 ans et +")),
    region_affichage = replace_na(region, "Non renseigné"),
    diagnosis_affichage = replace_na(diagnosis, "Non renseigné")
  )

bleu   <- "#2a78d6"
orange <- "#eb6834"

theme_dash <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#e1e0d9", linewidth = 0.3),
    axis.ticks = element_blank(),
    axis.text = element_text(color = "#898781"),
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(color = "#52514e", size = 10),
    legend.position = "top",
    legend.title = element_blank()
  )

# --- Petit composant "stat tile" (KPI) --------------------------------

stat_tile <- function(titre, valeur, sous_texte = NULL) {
  div(style = "background:#fcfcfb; border:1px solid #e1e0d9; border-radius:8px;
               padding:16px; text-align:center;",
      div(style = "color:#898781; font-size:13px; text-transform:uppercase;
                    letter-spacing:0.03em;", titre),
      div(style = "color:#0b0b0b; font-size:28px; font-weight:700; margin-top:4px;", valeur),
      if (!is.null(sous_texte))
        div(style = "color:#52514e; font-size:12px; margin-top:2px;", sous_texte)
  )
}

# ================================================================
# UI
# ================================================================

ui <- fluidPage(
  titlePanel("Tableau de bord - Consultations de santé, Cameroun"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      dateRangeInput("periode", "Période",
                      start = min(df$consultation_date), end = max(df$consultation_date),
                      min = min(df$consultation_date), max = max(df$consultation_date),
                      language = "fr", separator = " au "),
      selectInput("region", "Région", choices = sort(unique(df$region_affichage)),
                   multiple = TRUE, selected = NULL),
      selectInput("diagnostic", "Diagnostic", choices = sort(unique(df$diagnosis_affichage)),
                   multiple = TRUE, selected = NULL),
      selectInput("type_consult", "Type de consultation", choices = sort(unique(df$consultation_type)),
                   multiple = TRUE, selected = NULL),
      hr(),
      helpText("Aucune sélection dans un filtre = toutes les valeurs incluses.")
    ),

    mainPanel(
      width = 9,
      fluidRow(
        column(3, uiOutput("kpi_total")),
        column(3, uiOutput("kpi_rupture")),
        column(3, uiOutput("kpi_assurance")),
        column(3, uiOutput("kpi_cout"))
      ),
      br(),
      tabsetPanel(
        tabPanel("Vue d'ensemble",
                 br(),
                 plotOutput("plot_tendance", height = 320),
                 br(),
                 plotOutput("plot_age_genre", height = 320)
        ),
        tabPanel("Ruptures de stock",
                 br(),
                 plotOutput("plot_rupture_region", height = 320),
                 br(),
                 plotOutput("plot_rupture_top10", height = 380)
        ),
        tabPanel("Coûts",
                 br(),
                 plotOutput("plot_cout_diagnostic", height = 320),
                 br(),
                 plotOutput("plot_boxplot_cout", height = 380)
        ),
        tabPanel("Données filtrées",
                 br(),
                 DTOutput("table_donnees")
        )
      )
    )
  )
)

# ================================================================
# SERVER
# ================================================================

server <- function(input, output, session) {

  df_filtre <- reactive({
    d <- df %>%
      filter(consultation_date >= input$periode[1],
             consultation_date <= input$periode[2])
    if (length(input$region) > 0)       d <- d %>% filter(region_affichage %in% input$region)
    if (length(input$diagnostic) > 0)   d <- d %>% filter(diagnosis_affichage %in% input$diagnostic)
    if (length(input$type_consult) > 0) d <- d %>% filter(consultation_type %in% input$type_consult)
    d
  })

  # --- KPIs ---

  output$kpi_total <- renderUI({
    stat_tile("Consultations", comma(nrow(df_filtre())))
  })

  output$kpi_rupture <- renderUI({
    d <- df_filtre()
    stat_tile("Taux de rupture de stock", percent(mean(d$rupture_stock), accuracy = 0.1))
  })

  output$kpi_assurance <- renderUI({
    d <- df_filtre()
    stat_tile("Sans assurance", percent(mean(d$sans_assurance, na.rm = TRUE), accuracy = 0.1))
  })

  output$kpi_cout <- renderUI({
    d <- df_filtre()
    stat_tile("Coût moyen", round(mean(d$treatment_cost, na.rm = TRUE), 1))
  })

  # --- Vue d'ensemble ---

  output$plot_tendance <- renderPlot({
    d <- df_filtre() %>% filter(!is.na(categorie_diagnostic)) %>% count(mois, categorie_diagnostic)
    ggplot(d, aes(x = mois, y = n, color = categorie_diagnostic, group = categorie_diagnostic)) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
      scale_color_manual(values = c("Transmissible" = bleu, "Non-transmissible / nutritionnel" = orange)) +
      scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
      labs(title = "Consultations transmissibles vs non-transmissibles par mois", x = NULL, y = "Consultations") +
      theme_dash + theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$plot_age_genre <- renderPlot({
    d <- df_filtre() %>% filter(!is.na(tranche_age), gender %in% c("Male", "Female")) %>%
      count(tranche_age, gender)
    ggplot(d, aes(x = tranche_age, y = n, fill = gender)) +
      geom_col(position = position_dodge(width = 0.7), width = 0.6) +
      scale_fill_manual(values = c("Male" = bleu, "Female" = orange),
                          labels = c("Male" = "Homme", "Female" = "Femme")) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
      labs(title = "Consultations par tranche d'âge et genre", x = NULL, y = "Consultations") +
      theme_dash
  })

  # --- Ruptures de stock ---

  output$plot_rupture_region <- renderPlot({
    d <- df_filtre() %>% group_by(region_affichage) %>% summarise(taux = mean(rupture_stock)) %>%
      arrange(taux) %>% mutate(region_affichage = factor(region_affichage, levels = region_affichage))
    ggplot(d, aes(x = taux, y = region_affichage, fill = taux)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = percent(taux, accuracy = 0.1)), hjust = -0.15, size = 3.4, color = "#52514e") +
      scale_fill_gradient(low = "#9ec5f4", high = "#184f95", guide = "none") +
      scale_x_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Taux de rupture de stock par région", x = NULL, y = NULL) +
      theme_dash
  })

  output$plot_rupture_top10 <- renderPlot({
    d <- df_filtre() %>% group_by(facility_name) %>% summarise(n = n(), taux = mean(rupture_stock)) %>%
      filter(n >= 5) %>% arrange(desc(taux)) %>% slice_head(n = 10) %>%
      arrange(taux) %>% mutate(facility_name = factor(facility_name, levels = facility_name))
    ggplot(d, aes(x = taux, y = facility_name, fill = taux)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = percent(taux, accuracy = 0.1)), hjust = -0.15, size = 3.4, color = "#52514e") +
      scale_fill_gradient(low = "#5598e7", high = "#0d366b", guide = "none") +
      scale_x_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Top 10 des centres les plus touchés", subtitle = "Centres avec au moins 5 consultations",
           x = NULL, y = NULL) +
      theme_dash
  })

  # --- Coûts ---

  output$plot_cout_diagnostic <- renderPlot({
    d <- df_filtre() %>% filter(!is.na(treatment_cost), !is.na(diagnosis)) %>%
      group_by(diagnosis) %>% summarise(cout_moyen = mean(treatment_cost)) %>%
      arrange(cout_moyen) %>% mutate(diagnosis = factor(diagnosis, levels = diagnosis))
    ggplot(d, aes(x = cout_moyen, y = diagnosis, fill = cout_moyen)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = round(cout_moyen, 1)), hjust = -0.4, size = 3.4, color = "#52514e") +
      scale_fill_gradient(low = "#9ec5f4", high = "#184f95", guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.35))) +
      labs(title = "Coût moyen de traitement par diagnostic", x = NULL, y = NULL) +
      theme_dash
  })

  output$plot_boxplot_cout <- renderPlot({
    d <- df_filtre() %>% filter(!is.na(treatment_cost), !is.na(diagnosis))
    ggplot(d, aes(x = reorder(diagnosis, treatment_cost, median), y = treatment_cost)) +
      geom_boxplot(fill = bleu, alpha = 0.6, outlier.color = orange, outlier.size = 1.2) +
      coord_flip() +
      labs(title = "Dispersion du coût de traitement par diagnostic", x = NULL, y = "Coût de traitement") +
      theme_dash
  })

  # --- Table ---

  output$table_donnees <- renderDT({
    df_filtre() %>%
      select(patient_id, consultation_date, region, district, patient_age, gender,
             diagnosis, treatment_cost, medication_available, consultation_type, insurance_status) %>%
      datatable(options = list(pageLength = 15), rownames = FALSE)
  })
}

shinyApp(ui, server)
