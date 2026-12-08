# =====================================================================
# ui.R : interface de l'application (tableau de bord shinydashboard)
# =====================================================================

dashboardPage(
  skin = "blue",

  # ---- En-tête ----
  dashboardHeader(title = "Suivi Rollers"),

  # ---- Barre latérale : menu + filtres communs ----
  dashboardSidebar(
    sidebarMenu(
      id = "menu",
      menuItem("Vue d'ensemble", tabName = "ensemble", icon = icon("chart-line")),
      menuItem("Un athlète", tabName = "athlete", icon = icon("user")),
      menuItem("Comparaison", tabName = "comparaison", icon = icon("users")),
      menuItem("Tests physiques", tabName = "tests", icon = icon("bolt")),
      menuItem("Fraîcheur", tabName = "fraicheur", icon = icon("heart")),
      menuItem("Données", tabName = "donnees", icon = icon("table"))
    ),
    hr(),
    dateRangeInput(
      inputId = "periode", label = "Période",
      start = min(seances_init$date), end = max(seances_init$date),
      min = min(seances_init$date), max = max(seances_init$date),
      format = "dd/mm/yyyy", language = "fr", separator = " au "
    ),
    uiOutput("choix_athletes")
  ),

  # ---- Corps de l'application ----
  dashboardBody(
    tabItems(

      # ===== 1. Vue d'ensemble =====
      tabItem(
        tabName = "ensemble",
        fluidRow(
          valueBoxOutput("vb_seances", width = 3),
          valueBoxOutput("vb_distance", width = 3),
          valueBoxOutput("vb_charge", width = 3),
          valueBoxOutput("vb_record", width = 3)
        ),
        fluidRow(
          box(title = "Charge d'entraînement par semaine et par athlète",
              status = "primary", solidHeader = TRUE, width = 8,
              plotlyOutput("plot_heatmap", height = "350px")),
          box(title = "Distance totale (km)",
              status = "primary", solidHeader = TRUE, width = 4,
              plotlyOutput("plot_distance", height = "350px"))
        ),
        fluidRow(
          box(title = "Résumé par athlète",
              status = "primary", solidHeader = TRUE, width = 12,
              DTOutput("tab_classement"))
        )
      ),

      # ===== 2. Un athlète =====
      tabItem(
        tabName = "athlete",
        fluidRow(
          box(width = 12, uiOutput("choix_athlete"))
        ),
        fluidRow(
          valueBoxOutput("vb_fraicheur", width = 3),
          valueBoxOutput("vb_forme", width = 3),
          valueBoxOutput("vb_fatigue", width = 3),
          valueBoxOutput("vb_vmax", width = 3)
        ),
        fluidRow(
          box(title = "Vitesse", status = "primary", solidHeader = TRUE, width = 6,
              radioButtons("vitesse_ath", label = NULL, inline = TRUE,
                           choices = c("Vitesse maximale" = "vitesse_max",
                                       "Vitesse moyenne" = "vitesse_moy")),
              plotlyOutput("plot_ath_vitesse", height = "280px")),
          box(title = "Fraîcheur", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_ath_fraicheur", height = "335px"))
        ),
        fluidRow(
          box(title = "Charge hebdomadaire par type de séance",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_ath_charge", height = "300px")),
          box(title = "Profil par rapport au groupe (100 = meilleur du groupe)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_ath_profil", height = "300px"))
        ),
        fluidRow(
          box(title = "Fréquence cardiaque", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_ath_fc", height = "300px")),
          box(title = "Nombre de séances par type", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_ath_types", height = "300px"))
        )
      ),

      # ===== 3. Comparaison =====
      tabItem(
        tabName = "comparaison",
        fluidRow(
          box(width = 6, selectInput("var_comp", "Variable à comparer",
                                     choices = choix_variables)),
          box(width = 6, selectInput("type_comp", "Type de séance",
                                     choices = c("Toutes", types_seances)))
        ),
        fluidRow(
          box(title = "Évolution (moyenne par séance, semaine par semaine)",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_comp_evol", height = "350px"))
        ),
        fluidRow(
          box(title = "Distribution par athlète",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_comp_box", height = "350px"))
        )
      ),

      # ===== 4. Tests physiques =====
      tabItem(
        tabName = "tests",
        fluidRow(
          box(width = 12, selectInput("test", "Choisir un test", choices = choix_tests))
        ),
        fluidRow(
          box(title = "Évolution des résultats",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_tests_evol", height = "330px"))
        ),
        fluidRow(
          box(title = "Dernier test", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_tests_dernier", height = "330px")),
          box(title = "Progression depuis le premier test (%)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_tests_progres", height = "330px"))
        )
      ),

      # ===== 5. Fraîcheur =====
      tabItem(
        tabName = "fraicheur",
        fluidRow(
          box(title = "Évolution de la fraîcheur",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_fra_evol", height = "350px"))
        ),
        fluidRow(
          box(title = "Fraîcheur à la fin de la période",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plot_fra_actuelle", height = "320px")),
          box(title = "Comment lire la fraîcheur ?",
              status = "info", solidHeader = TRUE, width = 6,
              p("La ", strong("fraîcheur"), " est la différence entre la ",
                strong("forme"), " (charge moyenne des 42 derniers jours) et la ",
                strong("fatigue"), " (charge moyenne des 7 derniers jours)."),
              tags$ul(
                tags$li(strong("Frais"), " (> 5) : prêt pour une compétition."),
                tags$li(strong("Équilibré"), " (-10 à 5) : charge bien tolérée."),
                tags$li(strong("Fatigué"), " (-25 à -10) : fatigue importante."),
                tags$li(strong("Surmenage"), " (< -25) : risque de blessure.")
              ),
              p("Charge d'une séance = durée (min) × RPE / 10.")
          )
        )
      ),

      # ===== 6. Données =====
      tabItem(
        tabName = "donnees",
        fluidRow(
          box(title = "Tableau de données", status = "primary", solidHeader = TRUE, width = 8,
              radioButtons("jeu", label = NULL, inline = TRUE,
                           choices = c("Séances" = "seances", "Tests" = "tests")),
              DTOutput("table_donnees"),
              br(),
              downloadButton("telecharger", "Télécharger en CSV")),
          box(title = "Importer vos données (facultatif)", status = "warning",
              solidHeader = TRUE, width = 4,
              p("Sans fichier, l'application utilise les données du dossier ",
                code("data/"), ". Les fichiers importés doivent avoir les mêmes colonnes."),
              radioButtons("sep", "Séparateur", inline = TRUE,
                           choices = c("Virgule" = ",", "Point-virgule" = ";")),
              fileInput("f_seances", "Séances (CSV)", accept = ".csv"),
              fileInput("f_tests", "Tests (CSV)", accept = ".csv"),
              helpText("Colonnes des séances : ", paste(colonnes_seances, collapse = ", ")),
              helpText("Colonnes des tests : ", paste(colonnes_tests, collapse = ", ")))
        )
      )
    )
  )
)
