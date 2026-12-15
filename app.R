packages <- c("shiny", "shinydashboard", "tidyverse", "plotly", "DT")
manquants <- packages[!(packages %in% rownames(installed.packages()))]
if (length(manquants) > 0) install.packages(manquants)

library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)


fichiers_roller <- list.files(path = ".", pattern = "\\.(txt|csv)$", ignore.case = TRUE, recursive = TRUE, full.names = TRUE)
if (length(fichiers_roller) == 0) {
  fichiers_roller <- list.files(path = "..", pattern = "\\.(txt|csv)$", ignore.case = TRUE, recursive = TRUE, full.names = TRUE)
}
fichiers_roller <- fichiers_roller[!grepl("bilan_roller", basename(fichiers_roller), ignore.case = TRUE)]

if (length(fichiers_roller) == 0) {
  stop("Aucun fichier TXT ou CSV trouvé. Définis le répertoire de travail sur ton dossier de données.")
}


# Fonctions utilitaires
t_cible <- function(t_s, d_m, m) {
  i <- which(d_m >= m)[1]
  if (is.na(i)) NA_real_ else round(t_s[i], 2)
}

t_palier <- function(t_s, v, cible) {
  i <- which(v >= cible)[1]
  if (is.na(i)) NA_real_ else round(t_s[i], 2)
}

v_fixe <- function(t_s, v, sec) {
  i <- which(t_s >= sec)[1]
  if (is.na(i)) NA_real_ else round(v[i], 1)
}

# Lecture et synthèse des fichiers
essais_init <- map2_dfr(fichiers_roller, seq_along(fichiers_roller), \(f, idx) {
  meta <- readLines(f, n = 1, warn = FALSE) |> str_split(";") |> pluck(1)
  hz <- suppressWarnings(as.numeric(str_replace(meta[2], ",", ".")))
  if (is.na(hz) || hz <= 0) hz <- 24
  
  horodatage <- str_extract(meta[12], "\\d{2}/\\d{2}/\\d{4}\\s+\\d{2}:\\d{2}:\\d{2}")
  d_str <- str_extract(meta[12], "\\d{2}/\\d{2}/\\d{4}")
  
  dt_jour <- if (!is.na(d_str)) as.Date(d_str, format = "%d/%m/%Y") else as.Date(file.info(f)$mtime)
  dt_label <- if (!is.na(horodatage)) str_replace(horodatage, "\\s+", " à ") else format(file.info(f)$mtime, "%d/%m/%Y à %H:%M:%S")
  
  base_nom <- tools::file_path_sans_ext(basename(f))
  patineur <- str_remove_all(base_nom, "[0-9_\\-]+") |> str_trim() |> str_to_title()
  if (patineur == "") patineur <- "Athlète"
  
  raw <- tryCatch(
    read_delim(f, delim = ";", skip = 1, col_names = c("ms", "kmh", "ok", "v"),
               locale = locale(decimal_mark = ","), show_col_types = FALSE),
    error = function(e) NULL
  )
  if (is.null(raw) || nrow(raw) < 10) return(NULL)
  
  dat <- raw |>
    select(ms, kmh) |>
    drop_na() |>
    mutate(
      sec = (ms - first(ms)) / 1000,
      ms_v = kmh / 3.6,
      pas = c(1 / hz, diff(sec)),
      dist = cumsum(ms_v * pas)
    )
  
  pic_v <- max(dat$kmh, na.rm = TRUE)
  pos_pic <- which.max(dat$kmh)
  t_pic <- round(dat$sec[pos_pic], 2)
  t_zone90 <- round(sum(dat$pas[dat$kmh >= 0.90 * pic_v], na.rm = TRUE), 2)
  
  fin <- dat |> filter(row_number() >= pos_pic, kmh >= 0.5 * pic_v)
  v_sortie <- if (nrow(fin) > 0) last(fin$kmh) else pic_v
  chute_pct <- round(((pic_v - v_sortie) / pic_v) * 100, 1)
  
  depart <- dat |> filter(sec <= 2)
  acc_init <- if (nrow(depart) > 1) round((last(depart$ms_v) - first(depart$ms_v)) / max(depart$sec), 2) else NA_real_
  
  tibble(
    essai_id = idx,
    athlete = patineur,
    date = dt_jour,
    date_heure = dt_label,
    duree_s = round(max(dat$sec), 2),
    distance_m = round(max(dat$dist), 1),
    vmoy_kmh = round(mean(dat$kmh, na.rm = TRUE), 1),
    vmax_kmh = round(pic_v, 1),
    t_atteinte_vmax = t_pic,
    t_sup_90_vmax = t_zone90,
    decroissance_pct = chute_pct,
    v_1s = v_fixe(dat$sec, dat$kmh, 1),
    v_2s = v_fixe(dat$sec, dat$kmh, 2),
    v_3s = v_fixe(dat$sec, dat$kmh, 3),
    t_10m = t_cible(dat$sec, dat$dist, 10),
    t_20m = t_cible(dat$sec, dat$dist, 20),
    t_50m = t_cible(dat$sec, dat$dist, 50),
    t_15kmh = t_palier(dat$sec, dat$kmh, 15),
    t_25kmh = t_palier(dat$sec, dat$kmh, 25),
    t_30kmh = t_palier(dat$sec, dat$kmh, 30),
    acc_demarrage = acc_init
  )
}) |> arrange(date, date_heure)


ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Suivi Roller"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Groupe", tabName = "groupe", icon = icon("users")),
      menuItem("Individuel", tabName = "individuel", icon = icon("user"))
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "groupe",
        fluidRow(
          box(title = "Records personnels par athlète", status = "primary", solidHeader = TRUE, width = 12,
              DTOutput("tab_groupe_records"))
        ),
        fluidRow(
          box(title = "Distance totale (m) et Durée cumulée (s) par personne", status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_groupe_vol", height = "380px"))
        )
      ),
      
      tabItem(
        tabName = "individuel",
        fluidRow(
          box(width = 6, selectInput("sel_athlete", "1. Sélectionner l'athlète :", choices = sort(unique(essais_init$athlete)))),
          box(width = 6, uiOutput("ui_sel_date"))
        ),
        
        uiOutput("titre_records_ath"),
        fluidRow(
          valueBoxOutput("vb_ind_vmax_rp", width = 3),
          valueBoxOutput("vb_ind_acc_rp", width = 3),
          valueBoxOutput("vb_ind_dist_tot", width = 3),
          valueBoxOutput("vb_ind_duree_tot", width = 3)
        ),
        fluidRow(
          valueBoxOutput("vb_ind_10m_rp", width = 4),
          valueBoxOutput("vb_ind_20m_rp", width = 4),
          valueBoxOutput("vb_ind_50m_rp", width = 4)
        ),
        
        hr(),
        uiOutput("titre_seance_ath"),
        fluidRow(
          box(title = "Indicateurs clés de la séance", status = "info", solidHeader = TRUE, width = 6,
              DTOutput("tab_seance_detail")),
          box(title = "Temps de passage (Distances & Paliers) et Vitesses fixes", status = "info", solidHeader = TRUE, width = 6,
              DTOutput("tab_seance_splits"))
        ),
        fluidRow(
          box(title = "Comparaison Séance vs Records (Personnel & Groupe)", status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plot_ind_comparaison", height = "340px"))
        )
      )
    )
  )
)


server <- function(input, output, session) {
  
  output$tab_groupe_records <- renderDT({
    essais_init |>
      group_by(Athlète = athlete) |>
      summarise(
        `Nb essais` = n(),
        `Vmax record (km/h)` = max(vmax_kmh, na.rm = TRUE),
        `Accél. démarrage max (m/s²)` = max(acc_demarrage, na.rm = TRUE),
        `Record 0-10m (s)` = min(t_10m, na.rm = TRUE),
        `Record 0-20m (s)` = min(t_20m, na.rm = TRUE),
        `Record 0-50m (s)` = min(t_50m, na.rm = TRUE),
        .groups = "drop"
      ) |>
      datatable(rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })
  
  output$plot_groupe_vol <- renderPlotly({
    d <- essais_init |>
      group_by(athlete) |>
      summarise(
        `Distance totale (m)` = sum(distance_m, na.rm = TRUE),
        `Durée totale (s)` = sum(duree_s, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(-athlete, names_to = "Indicateur", values_to = "Valeur")
    
    p <- ggplot(d, aes(x = athlete, y = Valeur, fill = Indicateur)) +
      geom_col(position = "dodge") +
      labs(x = "Athlète", y = "Total cumulé", fill = NULL) +
      theme_minimal()
    ggplotly(p)
  })
  
  
  donnees_ath <- reactive({
    req(input$sel_athlete)
    essais_init |> filter(athlete == input$sel_athlete)
  })
  
  output$titre_records_ath <- renderUI({
    h4(strong(paste("Records personnels et bilan global de", input$sel_athlete)))
  })
  
  output$titre_seance_ath <- renderUI({
    h4(strong(paste("Analyse détaillée de la séance de", input$sel_athlete)))
  })
  
  output$ui_sel_date <- renderUI({
    d <- donnees_ath()
    choix <- setNames(d$essai_id, d$date_heure)
    selectInput("sel_essai", "2. Sélectionner la date et l'heure :", choices = choix)
  })
  
  output$vb_ind_vmax_rp <- renderValueBox({
    val <- max(donnees_ath()$vmax_kmh, na.rm = TRUE)
    valueBox(paste(val, "km/h"), paste("Record Vmax (", input$sel_athlete, ")"), icon = icon("bolt"), color = "red")
  })
  output$vb_ind_acc_rp <- renderValueBox({
    val <- max(donnees_ath()$acc_demarrage, na.rm = TRUE)
    valueBox(paste(val, "m/s²"), "Record Accélération", icon = icon("rocket"), color = "orange")
  })
  output$vb_ind_dist_tot <- renderValueBox({
    val <- round(sum(donnees_ath()$distance_m, na.rm = TRUE), 0)
    valueBox(paste(val, "m"), "Distance totale cumulée", icon = icon("road"), color = "blue")
  })
  output$vb_ind_duree_tot <- renderValueBox({
    val <- round(sum(donnees_ath()$duree_s, na.rm = TRUE), 0)
    valueBox(paste(val, "s"), "Durée totale cumulée", icon = icon("clock"), color = "purple")
  })
  
  output$vb_ind_10m_rp <- renderValueBox({
    val <- min(donnees_ath()$t_10m, na.rm = TRUE)
    valueBox(if (is.infinite(val)) "N/A" else paste(val, "s"), "Record 0-10m", icon = icon("stopwatch"), color = "olive")
  })
  output$vb_ind_20m_rp <- renderValueBox({
    val <- min(donnees_ath()$t_20m, na.rm = TRUE)
    valueBox(if (is.infinite(val)) "N/A" else paste(val, "s"), "Record 0-20m", icon = icon("stopwatch"), color = "green")
  })
  output$vb_ind_50m_rp <- renderValueBox({
    val <- min(donnees_ath()$t_50m, na.rm = TRUE)
    valueBox(if (is.infinite(val)) "N/A" else paste(val, "s"), "Record 0-50m", icon = icon("stopwatch"), color = "teal")
  })
  
  seance_sel <- reactive({
    req(input$sel_essai)
    donnees_ath() |> filter(essai_id == input$sel_essai) |> slice(1)
  })
  
  output$tab_seance_detail <- renderDT({
    s <- seance_sel()
    tibble(
      Indicateur = c("Distance (m)", "Durée (s)", "Vitesse moyenne (km/h)", "Vitesse max (km/h)",
                     "Temps d'atteinte Vmax (s)", "Temps > 90% Vmax (s)",
                     "Indice décroissance vitesse (%)", "Accélération démarrage (m/s²)"),
      Valeur = c(s$distance_m, s$duree_s, s$vmoy_kmh, s$vmax_kmh,
                 s$t_atteinte_vmax, s$t_sup_90_vmax, s$decroissance_pct, s$acc_demarrage)
    ) |> datatable(rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  
  output$tab_seance_splits <- renderDT({
    s <- seance_sel()
    tibble(
      Repère = c("Vitesse à 1s (km/h)", "Vitesse à 2s (km/h)", "Vitesse à 3s (km/h)",
                 "Passage 0-10m (s)", "Passage 0-20m (s)", "Passage 0-50m (s)",
                 "Palier 15 km/h (s)", "Palier 25 km/h (s)", "Palier 30 km/h (s)"),
      Valeur = c(s$v_1s, s$v_2s, s$v_3s, s$t_10m, s$t_20m, s$t_50m, s$t_15kmh, s$t_25kmh, s$t_30kmh)
    ) |> datatable(rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  
  output$plot_ind_comparaison <- renderPlotly({
    ath <- donnees_ath()
    s <- seance_sel()
    
    rp_vmax <- max(ath$vmax_kmh, na.rm = TRUE)
    rp_vmoy <- max(ath$vmoy_kmh, na.rm = TRUE)
    rp_acc  <- max(ath$acc_demarrage, na.rm = TRUE)
    rp_20m  <- min(ath$t_20m, na.rm = TRUE)
    
    grp_vmax <- max(essais_init$vmax_kmh, na.rm = TRUE)
    grp_vmoy <- max(essais_init$vmoy_kmh, na.rm = TRUE)
    grp_acc  <- max(essais_init$acc_demarrage, na.rm = TRUE)
    grp_20m  <- min(essais_init$t_20m, na.rm = TRUE)
    
    comp <- tibble(
      Critère = c("Vitesse Max", "Vitesse Moyenne", "Accél. Démarrage", "Explosivité 0-20m"),
      Pct_Seance = round(c(
        (s$vmax_kmh / rp_vmax) * 100,
        (s$vmoy_kmh / rp_vmoy) * 100,
        (s$acc_demarrage / rp_acc) * 100,
        if (!is.na(s$t_20m) && is.finite(rp_20m)) (rp_20m / s$t_20m) * 100 else NA_real_
      ), 1),
      Pct_Record_Groupe = round(c(
        (grp_vmax / rp_vmax) * 100,
        (grp_vmoy / rp_vmoy) * 100,
        (grp_acc / rp_acc) * 100,
        if (is.finite(rp_20m) && is.finite(grp_20m)) (rp_20m / grp_20m) * 100 else NA_real_
      ), 1)
    ) |> drop_na() |> mutate(x_num = row_number())
    
    lignes_ref <- bind_rows(
      tibble(x = 0.5, xend = nrow(comp) + 0.5, y = 100, Reference = "Record Personnel (100%)"),
      transmute(comp, x = x_num - 0.35, xend = x_num + 0.35, y = Pct_Record_Groupe, Reference = "Record Groupe")
    )
    
    plafond <- max(c(110, comp$Pct_Record_Groupe + 5), na.rm = TRUE)
    
    p <- ggplot(comp, aes(x = Critère)) +
      geom_col(aes(y = Pct_Seance, fill = Critère), show.legend = FALSE, width = 0.5) +
      geom_segment(
        data = lignes_ref,
        aes(x = x, xend = xend, y = y, yend = y, color = Reference),
        linewidth = 1.1
      ) +
      scale_color_manual(name = "Références", values = c("Record Personnel (100%)" = "red", "Record Groupe" = "#1f77b4")) +
      ylim(0, plafond) +
      labs(x = NULL, y = paste("% des Records de", input$sel_athlete)) +
      theme_minimal()
    
    ggplotly(p)
  })
}

shinyApp(ui = ui, server = server)
