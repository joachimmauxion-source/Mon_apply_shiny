library(shiny)
library(tidyverse)
library(plotly)
library(DT)

# Recherche des fichiers de données dans le projet
fichiers_roller <- list.files(path = ".", pattern = "\\.(txt|csv)$", ignore.case = TRUE, recursive = TRUE, full.names = TRUE)
if (length(fichiers_roller) == 0) {
  fichiers_roller <- list.files(path = "..", pattern = "\\.(txt|csv)$", ignore.case = TRUE, recursive = TRUE, full.names = TRUE)
}
fichiers_roller <- fichiers_roller[!str_detect(basename(fichiers_roller), "bilan_roller")]

if (length(fichiers_roller) == 0) {
  stop("Aucun fichier TXT ou CSV trouvé. Définir le répertoire de travail sur le dossier de données.")
}

# Fonctions utilitaires
t_cible <- function(t_s, d_m, m) {
  i <- which(d_m >= m)[1]
  if (is.na(i)) return(NA_real_) else return(round(t_s[i], 2))
}

t_palier <- function(t_s, v, cible) {
  i <- which(v >= cible)[1]
  if (is.na(i)) return(NA_real_) else return(round(t_s[i], 2))
}

v_fixe <- function(t_s, v, sec) {
  i <- which(t_s >= sec)[1]
  if (is.na(i)) return(NA_real_) else return(round(v[i], 1))
}

# Lecture et synthèse des fichiers avec map2 (package purrr)
liste_essais <- map2(fichiers_roller, seq_along(fichiers_roller), \(f, idx) {
  meta <- readLines(f, n = 1, warn = FALSE) |> str_split(";") |> pluck(1)
  hz <- suppressWarnings(as.numeric(str_replace(meta[2], ",", ".")))
  if (is.na(hz) || hz <= 0) hz <- 24
  
  info_temps <- str_trim(meta[12])
  dt_label <- if (!is.na(info_temps) && str_detect(info_temps, "/")) {
    info_temps
  } else {
    format(file.info(f)$mtime, "%d/%m/%Y %H:%M:%S")
  }
  
  d_str <- str_sub(dt_label, 1, 10)
  dt_jour <- suppressWarnings(as.Date(d_str, format = "%d/%m/%Y"))
  if (is.na(dt_jour)) dt_jour <- as.Date(file.info(f)$mtime)
  
  base_nom <- tools::file_path_sans_ext(basename(f))
  patineur <- gsub("[0-9_\\-]+", "", base_nom) |> str_trim() |> str_to_title()
  if (patineur == "") patineur <- "Athlète"
  
  raw <- read_delim(
    f,
    delim = ";",
    skip = 1,
    col_names = c("ms", "kmh", "ok", "v"),
    locale = locale(decimal_mark = ","),
    show_col_types = FALSE
  )
  
  if (nrow(raw) < 10) return(NULL)
  
  dat <- raw |>
    select(ms, kmh) |>
    filter(!is.na(ms), !is.na(kmh)) |>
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
  acc_init <- if (nrow(depart) > 1) {
    round((last(depart$ms_v) - first(depart$ms_v)) / max(depart$sec), 2)
  } else {
    NA_real_
  }
  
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
})

essais_init <- bind_rows(liste_essais) |> arrange(date, date_heure)

# Interface utilisateur Shiny standard
ui <- fluidPage(
  titlePanel("Suivi Roller"),
  
  tabsetPanel(
    tabPanel(
      "Groupe",
      br(),
      h4("Records personnels par athlète"),
      DTOutput("tab_groupe_records"),
      hr(),
      h4("Distance totale (m) et Durée cumulée (s) par personne"),
      plotlyOutput("plot_groupe_vol", height = "380px")
    ),
    
    tabPanel(
      "Individuel",
      br(),
      fluidRow(
        column(6, selectInput("sel_athlete", "1. Sélectionner l'athlète :", choices = sort(unique(essais_init$athlete)))),
        column(6, uiOutput("ui_sel_date"))
      ),
      hr(),
      uiOutput("titre_records_ath"),
      DTOutput("tab_ind_records"),
      hr(),
      uiOutput("titre_seance_ath"),
      fluidRow(
        column(
          6,
          h5("Indicateurs clés de la séance"),
          DTOutput("tab_seance_detail")
        ),
        column(
          6,
          h5("Temps de passage (Distances & Paliers) et Vitesses fixes"),
          DTOutput("tab_seance_splits")
        )
      ),
      hr(),
      h4("Comparaison Séance vs Records (Personnel & Groupe)"),
      plotlyOutput("plot_ind_comparaison", height = "340px")
    )
  )
)

# Serveur Shiny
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
    
    p <- ggplot(d) +
      aes(x = athlete, y = Valeur, fill = Indicateur) +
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
    h4(paste("Records personnels et bilan global de", input$sel_athlete))
  })
  
  output$titre_seance_ath <- renderUI({
    h4(paste("Analyse détaillée de la séance de", input$sel_athlete))
  })
  
  output$ui_sel_date <- renderUI({
    d <- donnees_ath()
    choix <- setNames(d$essai_id, d$date_heure)
    selectInput("sel_essai", "2. Sélectionner la date et l'heure :", choices = choix)
  })
  
  output$tab_ind_records <- renderDT({
    ath <- donnees_ath()
    r10 <- min(ath$t_10m, na.rm = TRUE)
    r20 <- min(ath$t_20m, na.rm = TRUE)
    r50 <- min(ath$t_50m, na.rm = TRUE)
    
    tibble(
      `Record Vmax (km/h)` = max(ath$vmax_kmh, na.rm = TRUE),
      `Record Accélération (m/s²)` = max(ath$acc_demarrage, na.rm = TRUE),
      `Distance cumulée (m)` = round(sum(ath$distance_m, na.rm = TRUE), 0),
      `Durée cumulée (s)` = round(sum(ath$duree_s, na.rm = TRUE), 0),
      `Record 0-10m (s)` = if (is.infinite(r10)) NA_real_ else r10,
      `Record 0-20m (s)` = if (is.infinite(r20)) NA_real_ else r20,
      `Record 0-50m (s)` = if (is.infinite(r50)) NA_real_ else r50
    ) |>
      datatable(rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })
  
  seance_sel <- reactive({
    req(input$sel_essai)
    donnees_ath() |> filter(essai_id == input$sel_essai) |> slice(1)
  })
  
  output$tab_seance_detail <- renderDT({
    s <- seance_sel()
    tibble(
      Indicateur = c(
        "Distance (m)", "Durée (s)", "Vitesse moyenne (km/h)", "Vitesse max (km/h)",
        "Temps d'atteinte Vmax (s)", "Temps > 90% Vmax (s)",
        "Indice décroissance vitesse (%)", "Accélération démarrage (m/s²)"
      ),
      Valeur = c(
        s$distance_m, s$duree_s, s$vmoy_kmh, s$vmax_kmh,
        s$t_atteinte_vmax, s$t_sup_90_vmax, s$decroissance_pct, s$acc_demarrage
      )
    ) |>
      datatable(rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  
  output$tab_seance_splits <- renderDT({
    s <- seance_sel()
    tibble(
      Repère = c(
        "Vitesse à 1s (km/h)", "Vitesse à 2s (km/h)", "Vitesse à 3s (km/h)",
        "Passage 0-10m (s)", "Passage 0-20m (s)", "Passage 0-50m (s)",
        "Palier 15 km/h (s)", "Palier 25 km/h (s)", "Palier 30 km/h (s)"
      ),
      Valeur = c(
        s$v_1s, s$v_2s, s$v_3s,
        s$t_10m, s$t_20m, s$t_50m,
        s$t_15kmh, s$t_25kmh, s$t_30kmh
      )
    ) |>
      datatable(rownames = FALSE, options = list(dom = "t", pageLength = 10))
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
    ) |>
      filter(!is.na(Pct_Seance)) |>
      mutate(x_num = row_number())
    
    ref_groupe <- comp |>
      mutate(x = x_num - 0.35, xend = x_num + 0.35, y = Pct_Record_Groupe, Reference = "Record Groupe") |>
      select(x, xend, y, Reference)
    
    lignes_ref <- bind_rows(
      tibble(x = 0.5, xend = nrow(comp) + 0.5, y = 100, Reference = "Record Personnel (100%)"),
      ref_groupe
    )
    
    plafond <- max(c(110, comp$Pct_Record_Groupe + 5), na.rm = TRUE)
    
    p <- ggplot(comp) +
      aes(x = Critère) +
      geom_col(aes(y = Pct_Seance, fill = Critère), show.legend = FALSE, width = 0.5) +
      geom_segment(
        data = lignes_ref,
        aes(x = x, xend = xend, y = y, yend = y, color = Reference),
        linewidth = 1.1
      ) +
      scale_color_manual(name = "Références", values = c("Record Personnel (100%)" = "red", "Record Groupe" = "blue")) +
      scale_y_continuous(limits = c(0, plafond)) +
      labs(x = NULL, y = paste("% des Records de", input$sel_athlete)) +
      theme_minimal()
    
    ggplotly(p)
  })
}

shinyApp(ui = ui, server = server)
