# ------------------------------------------------------------------
# Génération de données SIMULÉES de rollers de vitesse
# (à exécuter une seule fois, les CSV sont déjà fournis dans data/)
# Pour utiliser de vraies données : remplacer data/seances.csv et
# data/tests.csv en gardant les mêmes colonnes.
# ------------------------------------------------------------------
set.seed(2026)

athletes <- data.frame(
  athlete   = c("Léa M.", "Hugo B.", "Inès D.", "Tom L.",
                "Camille M.", "Lucas G.", "Manon R.", "Nathan F."),
  v_niveau  = c(1.03, 1.00, 0.97, 1.05, 0.99, 1.02, 0.95, 1.01), # niveau en vitesse
  fc_max    = c(192, 188, 195, 190, 193, 187, 196, 189),
  fc_repos  = c(46, 50, 48, 44, 52, 49, 47, 51),
  squat     = c(95, 120, 90, 135, 100, 125, 85, 130),            # kg
  cmj       = c(38, 44, 36, 48, 39, 46, 34, 45),                 # cm
  sprint    = c(19.2, 18.4, 19.8, 17.9, 19.0, 18.2, 20.1, 18.0), # s sur 200 m
  dist12    = c(5900, 5750, 5800, 6050, 5700, 6000, 5650, 6100)  # m en 12 min
)

# Paramètres par type de séance
types <- data.frame(
  type    = c("Endurance", "Vitesse", "Côtes", "Récupération", "Compétition"),
  duree   = c(90, 60, 65, 45, 40),
  rpe     = c(4, 8, 7, 2.5, 9),
  vmoy    = c(28, 30, 21, 24, 34),
  vmax    = c(36, 44, 32, 30, 48)
)

debut <- as.Date("2026-06-01")      # un lundi
nb_semaines <- 27                   # jusqu'au 6 décembre 2026

# Gabarit hebdomadaire (jour de la semaine -> type de séance)
gabarit <- c("Endurance", "Vitesse", "Récupération", "Côtes", "Vitesse", "Endurance")

seances <- NULL
for (i in seq_len(nrow(athletes))) {
  a <- athletes[i, ]
  for (w in 1:nb_semaines) {
    # cycle de charge : 3 semaines qui montent, 1 semaine de récupération
    cycle   <- c(0.85, 1.00, 1.15, 0.60)[(w - 1) %% 4 + 1]
    charge_sem <- cycle * (1 + 0.01 * w)
    # cas particuliers : blessure de Nathan (sept.), surcharge de Hugo (fin de saison)
    if (a$athlete == "Nathan F." && w %in% 14:16) charge_sem <- 0.1
    if (a$athlete == "Hugo B."   && w >= 25)      charge_sem <- 1.9 
    if (a$athlete == "Tom L."    && w >= 24)      charge_sem <- 0.4   # affûtage
    for (j in 1:6) {
      if (charge_sem < 0.2 && runif(1) < 0.85) next    # blessé : presque rien
      if (runif(1) < 0.12) next                        # séance manquée
      type <- gabarit[j]
      if (j == 6 && w %% 6 == 0) type <- "Compétition"
      p <- types[types$type == type, ]
      progres <- 1 + 0.0015 * w                         # progression au fil de la saison
      duree <- max(20, round(rnorm(1, p$duree * charge_sem^0.8, 7)))
      rpe   <- min(10, max(1, round(rnorm(1, p$rpe * (0.85 + 0.15 * charge_sem), 0.6))))
      vmoy  <- round(rnorm(1, p$vmoy, 0.9) * a$v_niveau * progres, 1)
      vmax  <- round(rnorm(1, p$vmax, 1.5) * a$v_niveau * progres, 1)
      fc_moy   <- round(a$fc_max * (0.60 + 0.035 * rpe) + rnorm(1, 0, 2))
      fc_repos <- round(a$fc_repos + 3 * (charge_sem > 1.1) + rnorm(1, 0, 1.5))
      seances <- rbind(seances, data.frame(
        date = debut + (w - 1) * 7 + (j - 1),
        athlete = a$athlete, type = type, duree_min = duree,
        distance_km = round(vmoy * duree / 60, 1),
        vitesse_moy = vmoy, vitesse_max = vmax,
        fc_moy = fc_moy, fc_repos = fc_repos, rpe = rpe
      ))
    }
  }
}
seances <- seances[order(seances$date, seances$athlete), ]

# Tests physiques toutes les 5 semaines (6 tests)
dates_tests <- as.Date("2026-06-02") + 35 * (0:5)
tests <- NULL
for (i in seq_len(nrow(athletes))) {
  a <- athletes[i, ]
  for (k in 0:5) {
    coef <- 1
    if (a$athlete == "Nathan F." && k == 4) coef <- -2   # petit recul après la blessure
    tests <- rbind(tests, data.frame(
      date = dates_tests[k + 1], athlete = a$athlete,
      sprint_200m_s = round(a$sprint * (1 - 0.004 * (k + coef)) + rnorm(1, 0, 0.08), 2),
      squat_kg      = round(a$squat  * (1 + 0.015 * (k + coef)) + rnorm(1, 0, 1.5)),
      cmj_cm        = round(a$cmj    * (1 + 0.010 * (k + coef)) + rnorm(1, 0, 0.5), 1),
      dist_12min_m  = round(a$dist12 * (1 + 0.010 * (k + coef)) + rnorm(1, 0, 25))
    ))
  }
}

write.csv(seances, "data/seances.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tests,   "data/tests.csv",   row.names = FALSE, fileEncoding = "UTF-8")
