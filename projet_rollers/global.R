# =====================================================================
# global.R : lu une seule fois au lancement de l'application
# (packages, données, fonctions utilisées par ui.R et server.R)
# =====================================================================

# ---- 1. Packages ------------------------------------------------------
# Les packages manquants sont installés automatiquement
packages <- c("shiny", "shinydashboard", "tidyverse", "plotly", "DT")
manquants <- packages[!(packages %in% rownames(installed.packages()))]
if (length(manquants) > 0) install.packages(manquants)

library(shiny)
library(shinydashboard)
library(tidyverse)   # dplyr, tidyr, ggplot2, lubridate...
library(plotly)
library(DT)

# ---- 2. Colonnes attendues dans les fichiers --------------------------
colonnes_seances <- c("date", "athlete", "type", "duree_min", "distance_km",
                      "vitesse_moy", "vitesse_max", "fc_moy", "fc_repos", "rpe")
colonnes_tests   <- c("date", "athlete", "sprint_200m_s", "squat_kg",
                      "cmj_cm", "dist_12min_m")

# ---- 3. Fonctions de préparation des données -------------------------
# Charge d'une séance = durée (min) x RPE (effort perçu de 1 à 10) / 10
preparer_seances <- function(df) {
  df |>
    mutate(date = as.Date(date), charge = duree_min * rpe / 10) |>
    arrange(date)
}

preparer_tests <- function(df) {
  df |>
    mutate(date = as.Date(date)) |>
    arrange(date)
}

# ---- 4. Données par défaut -------------------------------------------
seances_init <- read.csv("data/seances.csv", fileEncoding = "UTF-8-BOM") |>
  preparer_seances()
tests_init <- read.csv("data/tests.csv", fileEncoding = "UTF-8-BOM") |>
  preparer_tests()

types_seances <- sort(unique(seances_init$type))

# ---- 5. Calcul de la fraîcheur (modèle de Banister) -------------------
# forme    = moyenne mobile exponentielle de la charge sur 42 jours
# fatigue  = moyenne mobile exponentielle de la charge sur 7 jours
# fraîcheur = forme - fatigue
moyenne_mobile_exp <- function(x, n) {
  alpha <- 2 / (n + 1)
  y <- numeric(length(x))
  precedent <- 0
  for (i in seq_along(x)) {
    precedent <- alpha * x[i] + (1 - alpha) * precedent
    y[i] <- precedent
  }
  y
}

calcul_fraicheur <- function(seances) {
  seances |>
    group_by(athlete, date) |>
    summarise(charge = sum(charge), .groups = "drop") |>
    # on ajoute les jours sans séance (charge = 0)
    complete(athlete, date = seq(min(date), max(date), by = "day"),
             fill = list(charge = 0)) |>
    arrange(athlete, date) |>
    group_by(athlete) |>
    mutate(forme     = moyenne_mobile_exp(charge, 42),
           fatigue   = moyenne_mobile_exp(charge, 7),
           fraicheur = forme - fatigue) |>
    ungroup()
}

etat_fraicheur <- function(x) {
  cut(x, breaks = c(-Inf, -25, -10, 5, Inf),
      labels = c("Surmenage", "Fatigué", "Équilibré", "Frais"))
}

# ---- 6. Couleurs ------------------------------------------------------
couleurs_etat <- c("Surmenage" = "#dd4b39", "Fatigué" = "#f39c12",
                   "Équilibré" = "#00a65a", "Frais" = "#3c8dbc")
couleur_box   <- c("Surmenage" = "red", "Fatigué" = "yellow",
                   "Équilibré" = "green", "Frais" = "blue")
couleurs_types <- c("Endurance" = "#3c8dbc", "Vitesse" = "#dd4b39",
                    "Côtes" = "#f39c12", "Récupération" = "#00a65a",
                    "Compétition" = "#605ca8")

# ---- 7. Choix proposés à l'utilisateur -------------------------------
choix_variables <- c("Vitesse moyenne (km/h)" = "vitesse_moy",
                     "Vitesse maximale (km/h)" = "vitesse_max",
                     "Distance (km)" = "distance_km",
                     "Durée (min)" = "duree_min",
                     "Fréquence cardiaque moyenne (bpm)" = "fc_moy",
                     "Charge d'entraînement" = "charge")

choix_tests <- c("Vitesse : sprint 200 m (s)" = "sprint_200m_s",
                 "Force : squat (kg)" = "squat_kg",
                 "Puissance : saut CMJ (cm)" = "cmj_cm",
                 "Endurance : distance en 12 min (m)" = "dist_12min_m")

# ---- 8. Thème commun des graphiques ----------------------------------
theme_app <- theme_minimal(base_size = 12)
