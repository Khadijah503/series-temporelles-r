# Affiche les chiffres cités dans le texte du rapport : tests KPSS, ACF/PACF significatives,
# tests sur les résidus (Ljung-Box, Shapiro-Wilk), biais sur le test et paramètres des modèles retenus.
source(if (file.exists("00_chemins.R")) "00_chemins.R" else "code/00_chemins.R")
rd <- dir_res; r <- readRDS(file.path(rd, "results.rds"))
sig <- function(x, type = "acf", lm) {
  x <- na.omit(x); a <- if (type == "acf") Acf(x, plot = FALSE, lag.max = lm) else Pacf(x, plot = FALSE, lag.max = lm)
  l <- as.numeric(a$lag); v <- as.numeric(a$acf); k <- l > 0; l <- l[k]; v <- v[k]; b <- 1.96 / sqrt(length(x))
  i <- which(abs(v) > b); paste0(sprintf("%g(%.2f)", l[i], v[i]), collapse = " ")
}
for (nm in names(r)) {
  f <- file.path(rd, paste0("obj_", nm, ".rds")); if (!file.exists(f)) next
  o <- readRDS(f); m <- frequency(o$y); lm <- if (m > 1) 3 * m else 17; x <- r[[nm]]
  if (m > 1 && o$nd_plot == 0) { cat("ACF après D=1 seulement:", sig(o$ydiff, "acf", 6), "\n"); o$ydiff <- diff(o$ydiff); o$kpss_stat <- urca::ur.kpss(o$ydiff)@teststat }
  cat("\n#####", nm, "best:", o$best, "| lambda:", if (is.null(o$lambda)) "none" else o$lambda, "| nd:", x$ndiffs, "nsd:", x$nsdiffs, "nd_plot:", o$nd_plot, "\n")
  cat("KPSS niveau", round(x$kpss_lvl, 3), "| diff1", round(x$kpss_d1, 3), "| série stationnarisée", round(o$kpss_stat, 3), "\n")
  cat("ydiff ACF sig:", sig(o$ydiff, "acf", lm), "\nydiff PACF sig:", sig(o$ydiff, "pacf", lm), "\n")
  res <- residuals(o$final_fc); lr <- if (m == 12) 36 else if (m == 4) 16 else 15
  cat("resid ACF sig (", lr, "):", sig(res, "acf", lr), "\n")
  lb <- checkresiduals(o$final_fc, plot = FALSE); cat("LB Q*", round(lb$statistic, 2), "lags", lb$parameter, "p", signif(lb$p.value, 3), "\n")
  cat("resid mean", signif(mean(res, na.rm = TRUE), 3), "sd", signif(sd(res, na.rm = TRUE), 3), "shapiro p", signif(shapiro.test(as.numeric(na.omit(res)))$p.value, 3), "\n")
  te <- o$test
  for (k in head(x$acc$Modele, 4)) { fc <- o$fcs[[k]]$mean; cat(sprintf("  test %-35s ME=%.3f  (actual-mean) first=%.3f last=%.3f\n", k, mean(te - fc), te[1] - fc[1], te[length(te)] - fc[length(fc)])) }
  cat("  test actual: ", paste(round(te, 2), collapse = " "), "\n")
  cat("  train last:", paste(round(tail(o$train, if (m > 1) m else 5), 2), collapse = " "), "\n")
  print(o$final_fc$model)
}
