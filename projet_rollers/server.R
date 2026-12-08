# =====================================================================
# server.R : calculs et sorties de l'application
# =====================================================================

function(input, output, session) {

  # ===================================================================
  # 1. DONNÉES (objets réactifs)
  # ===================================================================

  # Séances : fichier importé si présent, sinon données par défaut
  seances <- reactive({
    if (is.null(input$f_seances)) return(seances_init)
    df <- read.csv(input$f_seances$datapath, sep = input$sep,
                   fileEncoding = "UTF-8-BOM")
    if (!all(colonnes_seances %in% names(df))) {
      showNotification("Fichier de séances ignoré : colonnes manquantes ou mauvais séparateur.",
                       type = "error")
      return(seances_init)
    }
    preparer_seances(df)
  })

  # Tests : même principe
  tests <- reactive({
    if (is.null(input$f_tests)) return(tests_init)
    df <- read.csv(input$f_tests$datapath, sep = input$sep,
                   fileEncoding = "UTF-8-BOM")
    if (!all(colonnes_tests %in% names(df))) {
      showNotification("Fichier de tests ignoré : colonnes manquantes ou mauvais séparateur.",
                       type = "error")
      return(tests_init)
    }
    preparer_tests(df)
  })

  liste_athletes <- reactive(sort(unique(seances()$athlete)))

  # Une couleur fixe par athlète (même couleur dans tous les graphiques)
  couleurs <- reactive({
    noms <- liste_athletes()
    setNames(scales::hue_pal()(length(noms)), noms)
  })

  # Quand de nouvelles données sont importées, on adapte la période
  observe({
    d <- seances()$date
    updateDateRangeInput(session, "periode", start = min(d), end = max(d),
                         min = min(d), max = max(d))
  })

  # Séances sur la période choisie
  seances_f <- reactive({
    d <- seances() |>
      filter(date >= input$periode[1], date <= input$periode[2])
    validate(need(nrow(d) > 0, "Aucune séance sur la période choisie."))
    d
  })

  # Séances de la période pour les athlètes cochés dans la barre latérale
  seances_fa <- reactive({
    req(input$athletes)
    seances_f() |> filter(athlete %in% input$athletes)
  })

  # Fraîcheur : calculée sur tout l'historique, puis limitée à la période
  fraicheur <- reactive(calcul_fraicheur(seances()))

  fraicheur_f <- reactive({
    fraicheur() |>
      filter(date >= input$periode[1], date <= input$periode[2])
  })

  # Fraîcheur à la dernière date de la période
  fraicheur_actuelle <- reactive({
    fraicheur_f() |>
      group_by(athlete) |>
      slice_max(date, n = 1, with_ties = FALSE) |>
      ungroup() |>
      mutate(etat = etat_fraicheur(fraicheur))
  })

  # Dernier test de chaque athlète (avant la fin de la période)
  derniers_tests <- reactive({
    tests() |>
      filter(date <= input$periode[2]) |>
      group_by(athlete) |>
      slice_max(date, n = 1, with_ties = FALSE) |>
      ungroup()
  })

  # Scores (0-100) pour comparer les qualités physiques de tout le groupe
  profil_groupe <- reactive({
    v <- seances_f() |>
      group_by(athlete) |>
      summarise(Vitesse = max(vitesse_max), .groups = "drop")
    t <- derniers_tests() |>
      transmute(athlete, Force = squat_kg, Puissance = cmj_cm,
                Endurance = dist_12min_m)
    left_join(v, t, by = "athlete") |>
      pivot_longer(-athlete, names_to = "qualite", values_to = "valeur") |>
      group_by(qualite) |>
      mutate(score = round(100 * valeur / max(valeur, na.rm = TRUE), 1)) |>
      ungroup()
  })

  # ===================================================================
  # 2. ENTRÉES CRÉÉES PAR LE SERVER (renderUI)
  # ===================================================================

  output$choix_athletes <- renderUI({
    selectizeInput("athletes", "Athlètes", choices = liste_athletes(),
                   selected = liste_athletes(), multiple = TRUE)
  })

  output$choix_athlete <- renderUI({
    selectInput("athlete", "Choisir un athlète", choices = liste_athletes())
  })

  # ===================================================================
  # 3. VUE D'ENSEMBLE
  # ===================================================================

  output$vb_seances <- renderValueBox({
    valueBox(nrow(seances_fa()), "Séances", icon = icon("calendar"), color = "blue")
  })

  output$vb_distance <- renderValueBox({
    valueBox(paste(round(sum(seances_fa()$distance_km)), "km"),
             "Distance totale", icon = icon("road"), color = "green")
  })

  output$vb_charge <- renderValueBox({
    valueBox(round(sum(seances_fa()$charge)),
             "Charge d'entraînement totale", icon = icon("fire"), color = "orange")
  })

  output$vb_record <- renderValueBox({
    d <- seances_fa() |> slice_max(vitesse_max, n = 1, with_ties = FALSE)
    valueBox(paste(d$vitesse_max, "km/h"),
             paste("Record de vitesse :", d$athlete),
             icon = icon("trophy"), color = "purple")
  })

  output$plot_heatmap <- renderPlotly({
    d <- seances_fa() |>
      mutate(semaine = floor_date(date, "week", week_start = 1)) |>
      group_by(athlete, semaine) |>
      summarise(charge = round(sum(charge)), .groups = "drop")
    p <- ggplot(d) +
      aes(x = semaine, y = athlete, fill = charge) +
      geom_tile(width = 7, color = "white") +
      scale_fill_gradient(low = "#ffffcc", high = "#bd0026") +
      labs(x = NULL, y = NULL, fill = "Charge") +
      theme_app
    ggplotly(p)
  })

  output$plot_distance <- renderPlotly({
    d <- seances_fa() |>
      group_by(athlete) |>
      summarise(distance = round(sum(distance_km)), .groups = "drop")
    p <- ggplot(d) +
      aes(x = reorder(athlete, distance), y = distance, fill = athlete) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = couleurs()) +
      labs(x = NULL, y = "Distance (km)") +
      theme_app
    ggplotly(p)
  })

  output$tab_classement <- renderDT({
    resume <- seances_fa() |>
      group_by(athlete) |>
      summarise(`Séances` = n(),
                `Distance (km)` = round(sum(distance_km)),
                `Vitesse moy. (km/h)` = round(mean(vitesse_moy), 1),
                `Vitesse max (km/h)` = round(max(vitesse_max), 1),
                `Charge totale` = round(sum(charge)),
                .groups = "drop")
    fra <- fraicheur_actuelle() |>
      transmute(athlete, `Fraîcheur` = round(fraicheur, 1), `État` = as.character(etat))
    resume |>
      left_join(fra, by = "athlete") |>
      rename(`Athlète` = athlete) |>
      arrange(desc(`Vitesse max (km/h)`)) |>
      datatable(rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })

  # ===================================================================
  # 4. UN ATHLÈTE
  # ===================================================================

  d_ath <- reactive({
    req(input$athlete)
    d <- seances_f() |> filter(athlete == input$athlete)
    validate(need(nrow(d) > 0, "Aucune séance pour cet athlète sur la période."))
    d
  })

  fra_ath <- reactive({
    req(input$athlete)
    fraicheur_actuelle() |> filter(athlete == input$athlete)
  })

  output$vb_fraicheur <- renderValueBox({
    f <- fra_ath()
    valueBox(round(f$fraicheur, 1), paste("Fraîcheur :", f$etat),
             icon = icon("heart"), color = unname(couleur_box[as.character(f$etat)]))
  })

  output$vb_forme <- renderValueBox({
    valueBox(round(fra_ath()$forme, 1), "Forme (charge sur 42 jours)",
             icon = icon("chart-line"), color = "light-blue")
  })

  output$vb_fatigue <- renderValueBox({
    valueBox(round(fra_ath()$fatigue, 1), "Fatigue (charge sur 7 jours)",
             icon = icon("fire"), color = "orange")
  })

  output$vb_vmax <- renderValueBox({
    valueBox(paste(max(d_ath()$vitesse_max), "km/h"), "Record de vitesse",
             icon = icon("bolt"), color = "purple")
  })

  output$plot_ath_vitesse <- renderPlotly({
    d <- d_ath() |> mutate(vitesse = .data[[input$vitesse_ath]])
    p <- ggplot(d) +
      aes(x = date, y = vitesse) +
      geom_point(aes(color = type), size = 2, alpha = 0.7) +
      geom_smooth(se = FALSE, color = "grey30", method = "loess", formula = y ~ x) +
      scale_color_manual(values = couleurs_types) +
      labs(x = NULL, y = "Vitesse (km/h)", color = "Type") +
      theme_app
    ggplotly(p)
  })

  output$plot_ath_fraicheur <- renderPlotly({
    req(input$athlete)
    d <- fraicheur_f() |>
      filter(athlete == input$athlete) |>
      select(date, Forme = forme, Fatigue = fatigue, `Fraîcheur` = fraicheur) |>
      pivot_longer(-date, names_to = "mesure", values_to = "valeur") |>
      mutate(valeur = round(valeur, 1))
    p <- ggplot(d) +
      aes(x = date, y = valeur, color = mesure) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(linewidth = 0.8) +
      scale_color_manual(values = c("Forme" = "#3c8dbc", "Fatigue" = "#f39c12",
                                    "Fraîcheur" = "#00a65a")) +
      labs(x = NULL, y = "Unités de charge", color = NULL) +
      theme_app
    ggplotly(p)
  })

  output$plot_ath_charge <- renderPlotly({
    d <- d_ath() |>
      mutate(semaine = floor_date(date, "week", week_start = 1)) |>
      group_by(semaine, type) |>
      summarise(charge = round(sum(charge)), .groups = "drop")
    p <- ggplot(d) +
      aes(x = semaine, y = charge, fill = type) +
      geom_col() +
      scale_fill_manual(values = couleurs_types) +
      labs(x = NULL, y = "Charge hebdomadaire", fill = "Type") +
      theme_app
    ggplotly(p)
  })

  output$plot_ath_profil <- renderPlotly({
    req(input$athlete)
    d <- profil_groupe()
    ath <- d |> filter(athlete == input$athlete) |>
      transmute(qualite, score, groupe = "Athlète")
    moy <- d |> group_by(qualite) |>
      summarise(score = round(mean(score, na.rm = TRUE), 1), .groups = "drop") |>
      mutate(groupe = "Moyenne du groupe")
    d2 <- bind_rows(ath, moy) |>
      mutate(qualite = factor(qualite, levels = c("Vitesse", "Force", "Puissance", "Endurance")))
    p <- ggplot(d2) +
      aes(x = qualite, y = score, fill = groupe) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Athlète" = "#3c8dbc", "Moyenne du groupe" = "grey70")) +
      labs(x = NULL, y = "Score (0-100)", fill = NULL) +
      theme_app
    ggplotly(p)
  })

  output$plot_ath_fc <- renderPlotly({
    d <- d_ath() |>
      select(date, `FC moyenne (séance)` = fc_moy, `FC de repos` = fc_repos) |>
      pivot_longer(-date, names_to = "mesure", values_to = "bpm")
    p <- ggplot(d) +
      aes(x = date, y = bpm, color = mesure) +
      geom_point(alpha = 0.6) +
      geom_smooth(se = FALSE, method = "loess", formula = y ~ x) +
      scale_color_manual(values = c("FC moyenne (séance)" = "#dd4b39", "FC de repos" = "#605ca8")) +
      labs(x = NULL, y = "bpm", color = NULL) +
      theme_app
    ggplotly(p)
  })

  output$plot_ath_types <- renderPlotly({
    d <- d_ath() |> count(type)
    p <- ggplot(d) +
      aes(x = type, y = n, fill = type) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = couleurs_types) +
      labs(x = NULL, y = "Nombre de séances") +
      theme_app
    ggplotly(p)
  })

  # ===================================================================
  # 5. COMPARAISON
  # ===================================================================

  d_comp <- reactive({
    d <- seances_fa()
    if (input$type_comp != "Toutes") d <- d |> filter(type == input$type_comp)
    validate(need(nrow(d) > 0, "Aucune séance de ce type pour cette sélection."))
    d |> mutate(valeur = .data[[input$var_comp]])
  })

  nom_variable <- reactive(names(choix_variables)[choix_variables == input$var_comp])

  output$plot_comp_evol <- renderPlotly({
    d <- d_comp() |>
      mutate(semaine = floor_date(date, "week", week_start = 1)) |>
      group_by(athlete, semaine) |>
      summarise(valeur = round(mean(valeur), 1), .groups = "drop")
    p <- ggplot(d) +
      aes(x = semaine, y = valeur, color = athlete) +
      geom_line() +
      geom_point(size = 1) +
      scale_color_manual(values = couleurs()) +
      labs(x = NULL, y = nom_variable(), color = "Athlète") +
      theme_app
    ggplotly(p)
  })

  output$plot_comp_box <- renderPlotly({
    p <- ggplot(d_comp()) +
      aes(x = reorder(athlete, valeur, FUN = median), y = valeur, fill = athlete) +
      geom_boxplot(show.legend = FALSE) +
      scale_fill_manual(values = couleurs()) +
      labs(x = NULL, y = nom_variable()) +
      theme_app
    ggplotly(p)
  })

  # ===================================================================
  # 6. TESTS PHYSIQUES
  # ===================================================================

  d_tests <- reactive({
    req(input$athletes)
    d <- tests() |>
      filter(athlete %in% input$athletes,
             date >= input$periode[1], date <= input$periode[2])
    validate(need(nrow(d) > 0, "Aucun test sur la période choisie."))
    d |> mutate(valeur = .data[[input$test]])
  })

  nom_test <- reactive(names(choix_tests)[choix_tests == input$test])

  output$plot_tests_evol <- renderPlotly({
    p <- ggplot(d_tests()) +
      aes(x = date, y = valeur, color = athlete) +
      geom_line() +
      geom_point(size = 2) +
      scale_color_manual(values = couleurs()) +
      labs(x = NULL, y = nom_test(), color = "Athlète") +
      theme_app
    ggplotly(p)
  })

  output$plot_tests_dernier <- renderPlotly({
    d <- d_tests() |>
      group_by(athlete) |>
      slice_max(date, n = 1, with_ties = FALSE) |>
      ungroup()
    # pour le sprint, le meilleur est le temps le plus petit
    ordre <- if (input$test == "sprint_200m_s") -d$valeur else d$valeur
    p <- ggplot(d) +
      aes(x = reorder(athlete, ordre), y = valeur, fill = athlete) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = couleurs()) +
      labs(x = NULL, y = nom_test()) +
      theme_app
    ggplotly(p)
  })

  output$plot_tests_progres <- renderPlotly({
    d <- d_tests() |>
      group_by(athlete) |>
      arrange(date) |>
      summarise(progres = round(100 * (last(valeur) - first(valeur)) / first(valeur), 1),
                .groups = "drop")
    # pour le sprint, un temps plus petit est une amélioration
    if (input$test == "sprint_200m_s") d$progres <- -d$progres
    p <- ggplot(d) +
      aes(x = reorder(athlete, progres), y = progres, fill = athlete) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = couleurs()) +
      labs(x = NULL,
           y = if (input$test == "sprint_200m_s") "Amélioration du temps (%)" else "Progression (%)") +
      theme_app
    ggplotly(p)
  })

  # ===================================================================
  # 7. FRAÎCHEUR
  # ===================================================================

  output$plot_fra_evol <- renderPlotly({
    req(input$athletes)
    d <- fraicheur_f() |>
      filter(athlete %in% input$athletes) |>
      mutate(fraicheur = round(fraicheur, 1))
    p <- ggplot(d) +
      aes(x = date, y = fraicheur, color = athlete) +
      geom_hline(yintercept = c(5, -10, -25), linetype = "dashed", color = "grey60") +
      geom_line() +
      scale_color_manual(values = couleurs()) +
      labs(x = NULL, y = "Fraîcheur (forme - fatigue)", color = "Athlète") +
      theme_app
    ggplotly(p)
  })

  output$plot_fra_actuelle <- renderPlotly({
    req(input$athletes)
    d <- fraicheur_actuelle() |>
      filter(athlete %in% input$athletes) |>
      mutate(fraicheur = round(fraicheur, 1))
    p <- ggplot(d) +
      aes(x = reorder(athlete, fraicheur), y = fraicheur, fill = etat) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = couleurs_etat) +
      labs(x = NULL, y = "Fraîcheur", fill = "État") +
      theme_app
    ggplotly(p)
  })

  # ===================================================================
  # 8. DONNÉES
  # ===================================================================

  donnees_affichees <- reactive({
    if (input$jeu == "seances") seances() else tests()
  })

  output$table_donnees <- renderDT({
    datatable(donnees_affichees(), rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$telecharger <- downloadHandler(
    filename = function() paste0(input$jeu, ".csv"),
    content = function(file) write.csv(donnees_affichees(), file, row.names = FALSE)
  )
}
