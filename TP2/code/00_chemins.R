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
