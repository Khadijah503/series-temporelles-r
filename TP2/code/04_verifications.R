# Affiche les chiffres cités dans le texte du rapport : tests KPSS, ACF/PACF significatives,
# tests sur les résidus (Ljung-Box, Shapiro-Wilk), biais sur le test et paramètres des modèles retenus.
source(if (file.exists("00_chemins.R")) "00_chemins.R" else "code/00_chemins.R")
rd <- dir_res; r <- readRDS(file.path(rd, "results.rds"))
horizons <- c(wmurders = 5L, austa = 8L, qcement = 8L, elecequip = 24L, debitcards = 24L, goog200 = 20L)
if (length(r) != length(horizons) || !setequal(names(r), names(horizons)))
  stop("results.rds doit contenir exactement les six séries du TP2.")
objets <- file.path(rd, paste0("obj_", names(horizons), ".rds"))
if (any(!file.exists(objets)))
  stop("Objets de série manquants : ", paste(basename(objets[!file.exists(objets)]), collapse = ", "))
sig <- function(x, type = "acf", lm) {
  x <- na.omit(x); a <- if (type == "acf") Acf(x, plot = FALSE, lag.max = lm) else Pacf(x, plot = FALSE, lag.max = lm)
  # forecast::Acf/Pacf expriment déjà les retards en nombre d'observations.
  l <- as.numeric(a$lag); v <- as.numeric(a$acf); k <- l > 0; l <- l[k]; v <- v[k]; b <- 1.96 / sqrt(length(x))
  i <- which(abs(v) > b); paste0(sprintf("%g(%.2f)", l[i], v[i]), collapse = " ")
}
for (nm in names(r)) {
  f <- file.path(rd, paste0("obj_", nm, ".rds"))
  o <- diagnostic_series(readRDS(f)); m <- frequency(o$y); lm <- if (m > 1) 3 * m else 17; x <- r[[nm]]
  cat("\n#####", nm, "best:", o$best, "| lambda:", if (is.null(o$lambda)) "none" else o$lambda, "| d figure:", o$diagnostic_d, "D figure:", o$diagnostic_D, "\n")
  stopifnot(isTRUE(all.equal(o$y, get(nm))), length(o$test) == x$h, x$h == horizons[[nm]],
            identical(o$best, x$best),
            identical(x$acc$Modele[which.min(x$acc$score)], x$best))
  if (m > 1) cat("KPSS après différence saisonnière seule:", o$kpss_seasonal, "\n")
  cat("KPSS niveau", round(x$kpss_lvl, 3), "| diff1", round(x$kpss_d1, 3), "| série stationnarisée", round(o$kpss_stat, 3), "\n")
  cat("ydiff ACF sig:", sig(o$ydiff, "acf", lm), "\nydiff PACF sig:", sig(o$ydiff, "pacf", lm), "\n")
  res <- residuals(o$final_fc); lr <- if (m == 12) 36 else if (m == 4) 16 else 15
  cat("resid ACF sig (", lr, "):", sig(res, "acf", lr), "\n")
  lb <- checkresiduals(o$final_fc, plot = FALSE); cat("LB Q*", round(lb$statistic, 2), "df", lb$parameter, "p", signif(lb$p.value, 3), "\n")
  stopifnot(abs(lb$p.value - x$lb_p) < 1e-10)
  cat("resid mean", signif(mean(res, na.rm = TRUE), 3), "sd", signif(sd(res, na.rm = TRUE), 3), "shapiro p", signif(shapiro.test(as.numeric(na.omit(res)))$p.value, 3), "\n")
  te <- o$test
  for (k in head(x$acc$Modele, 4)) { fc <- o$fcs[[k]]$mean; cat(sprintf("  test %-35s ME=%.3f  (actual-mean) first=%.3f last=%.3f\n", k, mean(te - fc), te[1] - fc[1], te[length(te)] - fc[length(fc)])) }
  cat("  test actual: ", paste(round(te, 2), collapse = " "), "\n")
  cat("  train last:", paste(round(tail(o$train, if (m > 1) m else 5), 2), collapse = " "), "\n")
  # Recalcul indépendant des métriques à partir des prévisions et observations.
  scale <- mean(abs(diff(o$train, lag = m)))
  for (k in x$acc$Modele) {
    e <- as.numeric(o$test - o$fcs[[k]]$mean)
    actual <- c(sqrt(mean(e^2)), mean(abs(e)), 100 * mean(abs(e / o$test)), mean(abs(e)) / scale)
    stored <- as.numeric(x$acc[x$acc$Modele == k, c("RMSE", "MAE", "MAPE", "MASE")])
    stopifnot(max(abs(actual - stored)) < 1e-8)
    ce <- o$cv_err[[k]]
    stopifnot(abs(sqrt(mean(ce^2, na.rm = TRUE)) - x$acc$`RMSE CV`[x$acc$Modele == k]) < 1e-8)
  }
  fc <- o$final_fc
  expected <- cbind(as.numeric(fc$mean), fc$lower[, 1], fc$upper[, 1], fc$lower[, 2], fc$upper[, 2])
  stopifnot(max(abs(as.matrix(x$final_table[, -1]) - expected)) < 1e-10)
  # Ré-estimer les six choix conservés confirme aussi les prévisions enregistrées.
  y <- o$y; h <- x$h
  refit <- switch(o$best,
    "Holt amorti" = holt(y, h = h, damped = TRUE),
    "Drift" = rwf(y, h = h, drift = TRUE),
    "Holt-Winters multiplicatif" = forecast(ets(y, model = "MAM", damped = FALSE), h = h),
    "ETS(M,A,M)" = forecast(ets(y, model = "MAM", damped = FALSE), h = h),
    "STL + ETS" = stlf(y, h = h, method = "ets", lambda = o$lambda, biasadj = !is.null(o$lambda)))
  if (is.null(refit)) stop("Ré-estimation non définie pour le modèle retenu : ", o$best)
  delta <- max(abs(c(refit$mean - fc$mean, refit$lower - fc$lower, refit$upper - fc$upper)))
  stopifnot(delta < 1e-5)
  cat("Ré-estimation du modèle final : écart maximal prévisions/intervalles =", delta, "\n")
  ce <- o$cv_err[[o$best]]
  cat("VC :", sum(rowSums(is.finite(ce)) > 0), "origines dont", sum(rowSums(is.finite(ce)) == x$h), "fenêtres complètes\n")
  cat("Paramètres du modèle final:\n"); print(o$final_fc$model$par)
  cat("Métriques, classement et table de prévision vérifiés.\n")
}
cat("\nEnvironnement de vérification:\n"); print(sessionInfo())
