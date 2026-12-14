# Chemins communs à tous les scripts et chargement des packages.
# Les scripts se lancent depuis le dossier code/ (Rscript 01_analyse.R)
# ou depuis la racine du projet (Rscript code/01_analyse.R).
suppressPackageStartupMessages({
  library(fpp2)    # séries du TP et package forecast
  library(urca)    # test KPSS
  library(ragg)    # export des figures en PNG
})
racine  <- if (file.exists("code/00_chemins.R")) normalizePath(".") else normalizePath("..")
dir_fig <- file.path(racine, "figures")    # graphiques du rapport
dir_res <- file.path(racine, "resultats")  # résultats des calculs (.rds, .csv)
dir_rap <- file.path(racine, "rapport")    # rapport PDF
for (d in c(dir_fig, dir_res, dir_rap)) dir.create(d, showWarnings = FALSE)

# Les graphiques ACF/PACF décrivent les différences du candidat ARIMA effectivement
# comparé. Les tests exploratoires enregistrés dans obj_*.rds restent inchangés.
diagnostic_series <- function(o) {
  ar <- grep("^ARIMA", names(o$fcs), value = TRUE)
  ord <- if (length(ar)) arimaorder(o$fcs[[ar[1]]]$model) else NULL
  d <- if (is.null(ord)) o$nd_plot else unname(ord["d"])
  D <- if (!is.null(ord) && "D" %in% names(ord)) unname(ord["D"]) else 0L
  z <- if (is.null(o$lambda)) o$y else BoxCox(o$y, o$lambda)
  o$kpss_seasonal <- if (frequency(z) > 1) ur.kpss(diff(z, lag = frequency(z)))@teststat else NA_real_
  if (D > 0) z <- diff(z, lag = frequency(z), differences = D)
  if (d > 0) z <- diff(z, differences = d)
  o$ydiff <- z; o$diagnostic_d <- d; o$diagnostic_D <- D
  o$kpss_stat <- ur.kpss(z)@teststat
  o
}

# Une proximité des prévisions ponctuelles n'établit pas l'équivalence des modèles
# ni de leurs intervalles. Les anciens résultats utilisaient le signe égal.
model_labels <- function(x) gsub(" = ", " ≈ ", x, fixed = TRUE)
