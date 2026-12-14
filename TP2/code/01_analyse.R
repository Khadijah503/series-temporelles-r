# TP2 Séries temporelles : recherche de la meilleure prévision pour six séries du package fpp2.
# Pour chaque série : découpage apprentissage / test (les h dernières valeurs), modèles candidats,
# précision sur le test, validation croisée (tsCV), choix du modèle, contrôle des résidus, prévision finale.
# Les résultats sont enregistrés dans resultats/ (results.rds et obj_<série>.rds).
# Durée : une dizaine de minutes (la validation croisée est longue).
# Option : ONLY_SERIES=austa Rscript 01_analyse.R pour ne relancer qu'une série.
source(if (file.exists("00_chemins.R")) "00_chemins.R" else "code/00_chemins.R")
set.seed(1)
res_dir <- dir_res

# debitcards est en milliards d'ISK : échelle contrôlée sur Statistics Iceland (2005, p. 6).
series <- list(
  wmurders   = list(y = wmurders,   h = 5,  ylab = "Meurtres de femmes / 100 000 hab."),
  austa      = list(y = austa,      h = 8,  ylab = "Arrivées de touristes (millions)"),
  qcement    = list(y = qcement,    h = 8,  ylab = "Production de ciment (Mt)"),
  elecequip  = list(y = elecequip,  h = 24, ylab = "Indice de commandes (2005 = 100)"),
  debitcards = list(y = debitcards, h = 24, ylab = "Dépenses par carte de débit (milliards ISK)"),
  goog200    = list(y = goog200,    h = 20, ylab = "Cours de clôture (USD)")
)

# ---- Modèles candidats --------------------------------------------------------
# Chaque candidat est une fonction (y, h) qui renvoie un objet forecast.
# Les ordres de l'ARIMA et la forme de l'ETS directs sont choisis sur l'apprentissage,
# puis gardés fixes pendant la validation croisée. Les méthodes STL sélectionnent
# à nouveau leur modèle non saisonnier à chaque appel de stlf().
make_candidates <- function(train, h, lambda, seasonal) {
  m <- frequency(train)
  c_list <- list(
    "Moyenne"        = function(y, h) meanf(y, h = h),
    "Naïf"           = function(y, h) naive(y, h = h),
    "Drift"          = function(y, h) rwf(y, h = h, drift = TRUE)
  )
  if (seasonal) c_list[["Naïf saisonnier"]] <- function(y, h) snaive(y, h = h)

  # ETS automatique (sans et avec Box-Cox si pertinent)
  e1 <- ets(train)
  comp1 <- paste0(e1$components[1:3], collapse = ""); d1 <- as.logical(e1$components[4])
  nm1 <- paste0("ETS(", paste(e1$components[1:3], collapse = ","), ")", ifelse(d1, " amorti", ""))
  nm1 <- sub("ETS\\((.),(.),(.)\\) amorti", "ETS(\\1,\\2d,\\3)", nm1)
  c_list[[nm1]] <- local({cc <- comp1; dd <- d1; function(y, h) forecast(ets(y, model = cc, damped = dd), h = h)})

  if (!is.null(lambda)) {
    e2 <- ets(train, lambda = lambda, biasadj = TRUE)
    comp2 <- paste0(e2$components[1:3], collapse = ""); d2 <- as.logical(e2$components[4])
    nm2 <- paste0("ETS(", paste(e2$components[1:3], collapse = ","), ")", ifelse(d2, " amorti", ""), " + Box-Cox")
    nm2 <- sub("ETS\\((.),(.),(.)\\) amorti", "ETS(\\1,\\2d,\\3)", nm2)
    c_list[[nm2]] <- local({cc <- comp2; dd <- d2; function(y, h) forecast(ets(y, model = cc, damped = dd, lambda = lambda, biasadj = TRUE), h = h)})
  }

  if (!seasonal) {
    c_list[["Holt"]]        <- function(y, h) holt(y, h = h)
    c_list[["Holt amorti"]] <- function(y, h) holt(y, h = h, damped = TRUE)
    c_list[["SES"]]         <- function(y, h) ses(y, h = h)
  } else {
    c_list[["Holt-Winters additif"]]       <- function(y, h) forecast(ets(y, model = "AAA", damped = FALSE), h = h)
    c_list[["Holt-Winters multiplicatif"]] <- function(y, h) forecast(ets(y, model = "MAM", damped = FALSE), h = h)
    c_list[["HW multiplicatif amorti"]]    <- function(y, h) forecast(ets(y, model = "MAM", damped = TRUE), h = h)
    c_list[["STL + ETS"]]   <- function(y, h) stlf(y, h = h, method = "ets", lambda = lambda, biasadj = !is.null(lambda))
    c_list[["STL + ARIMA"]] <- function(y, h) stlf(y, h = h, method = "arima", lambda = lambda, biasadj = !is.null(lambda))
  }

  # ARIMA automatique (recherche non stepwise dans les bornes par défaut, AICc).
  a1 <- auto.arima(train, lambda = lambda, biasadj = !is.null(lambda), stepwise = FALSE, approximation = FALSE)
  ord <- arimaorder(a1); drift <- "drift" %in% names(coef(a1))
  cst <- "intercept" %in% names(coef(a1)) || "mean" %in% names(coef(a1))
  seas <- if (length(ord) > 3) ord[4:6] else c(0, 0, 0)
  nmA <- paste0("ARIMA(", paste(ord[1:3], collapse = ","), ")",
                if (length(ord) > 3) paste0("(", paste(seas, collapse = ","), ")[", m, "]") else "",
                if (drift) " avec drift" else if (cst) " avec constante" else "",
                if (!is.null(lambda)) " + Box-Cox" else "")
  c_list[[nmA]] <- function(y, h) forecast(Arima(y, order = ord[1:3], seasonal = seas, include.drift = drift,
                                                 include.mean = cst, lambda = lambda, biasadj = !is.null(lambda),
                                                 method = "ML"), h = h)
  attr(c_list, "auto_arima") <- a1
  attr(c_list, "auto_ets") <- e1
  c_list
}

safe_fc <- function(f, y, h) tryCatch(f(y, h), error = function(e) NULL)

only <- Sys.getenv("ONLY_SERIES")
results <- if (nzchar(only) && file.exists(file.path(res_dir, "results.rds"))) readRDS(file.path(res_dir, "results.rds")) else list()
if (nzchar(only)) series <- series[strsplit(only, ",")[[1]]]

for (nm in names(series)) {
  cat("\n================ ", nm, " ================\n")
  s <- series[[nm]]; y <- s$y; h <- s$h; m <- frequency(y)
  seasonal <- m > 1
  n <- length(y)
  train <- head(y, n - h); test <- tail(y, h)

  # --- exploration / tests ---
  lam <- BoxCox.lambda(train)
  # transformation de Box-Cox seulement quand la variance dépend clairement du niveau
  use_lambda <- NULL
  if (nm %in% c("qcement", "debitcards")) use_lambda <- round(lam, 2)
  nd <- ndiffs(if (is.null(use_lambda)) y else BoxCox(y, use_lambda))
  nsd <- if (seasonal) nsdiffs(if (is.null(use_lambda)) y else BoxCox(y, use_lambda)) else NA
  kpss_lvl <- summary(ur.kpss(y))@teststat
  kpss_d1  <- summary(ur.kpss(diff(y)))@teststat
  lb_raw <- Box.test(y, lag = min(10, 2 * m), type = "Ljung-Box")$p.value

  # --- série stationnarisée (pour ACF/PACF) ---
  ytr <- if (is.null(use_lambda)) y else BoxCox(y, use_lambda)
  ydiff <- if (seasonal && !is.na(nsd) && nsd > 0) diff(ytr, lag = m) else ytr
  nd_plot <- if (!seasonal) nd else as.integer(nd > 0 && !(nsd > 0 && ndiffs(ydiff) == 0))
  if (nd_plot > 0) ydiff <- diff(ydiff, differences = nd_plot)
  kpss_stat <- summary(ur.kpss(ydiff))@teststat

  # --- candidats et précision sur le test ---
  cands <- make_candidates(train, h, use_lambda, seasonal)
  fcs <- lapply(cands, safe_fc, y = train, h = h)
  fcs <- fcs[!sapply(fcs, is.null)]
  # Regroupement des prévisions proches sur ce découpage (pas des lois prédictives).
  # Le premier candidat représente le groupe en VC ; ce raccourci est signalé dans le rapport.
  tol <- 1e-3 * sd(train); keep <- character(0); alias <- list()
  for (k in names(fcs)) {
    dup <- Filter(function(j) max(abs(fcs[[j]]$mean - fcs[[k]]$mean)) < tol, keep)
    if (length(dup)) alias[[dup[1]]] <- c(alias[[dup[1]]], k) else keep <- c(keep, k)
  }
  fcs <- fcs[keep]
  disp <- setNames(sapply(keep, function(k) paste(c(k, alias[[k]]), collapse = " ≈ ")), keep)
  lbp <- sapply(fcs, function(f) tryCatch(checkresiduals(f, plot = FALSE)$p.value, error = function(e) NA))
  acc <- t(sapply(fcs, function(f) accuracy(f, test)["Test set", c("RMSE", "MAE", "MAPE", "MASE")]))
  # la MASE est calculée par accuracy() avec l'échelle de l'apprentissage
  acc_df <- data.frame(Modele = rownames(acc), acc, row.names = NULL, check.names = FALSE)

  # --- VC exploratoire : origines successives sur y, tous les pas disponibles ---
  # Les structures des candidats directs et lambda restent fixés à partir de train : ce n'est pas une
  # évaluation indépendante de toute la procédure de sélection aux premières origines.
  init <- switch(nm, wmurders = 20, austa = 15, goog200 = 120, n - h - 48)
  cv_err <- lapply(setNames(names(fcs), names(fcs)), function(k)
    tryCatch(tsCV(y, function(x, h) cands[[k]](x, h), h = h, initial = init), error = function(e) NULL))
  cv <- sapply(cv_err, function(e) if (is.null(e)) NA else sqrt(mean(e^2, na.rm = TRUE)))
  acc_df$`RMSE CV` <- cv[acc_df$Modele]
  acc_df$`LB p` <- lbp[acc_df$Modele]
  acc_df$Affichage <- disp[acc_df$Modele]
  acc_df <- acc_df[order(acc_df$RMSE), ]
  print(acc_df, digits = 4)

  # --- choix : plus petite somme du rang sur le test et du rang en validation croisée ---
  acc_df$rang_test <- rank(acc_df$RMSE); acc_df$rang_cv <- rank(acc_df$`RMSE CV`, na.last = "keep")
  acc_df$score <- acc_df$rang_test + acc_df$rang_cv
  best <- acc_df$Modele[which.min(acc_df$score)]
  best_test <- acc_df$Modele[1]
  cat("Meilleur sur le test :", best_test, " | Modèle retenu :", best, "\n")


  # --- modèle final ré-estimé sur toute la série ---
  final_fc <- cands[[best]](y, h)
  fit_final <- final_fc$model
  lb <- tryCatch(checkresiduals(final_fc, plot = FALSE), error = function(e) NULL)
  lb_p <- if (!is.null(lb)) lb$p.value else NA
  saveRDS(list(y = y, train = train, test = test, ydiff = ydiff, nd_plot = nd_plot, kpss_stat = kpss_stat,
               fcs = fcs, disp = disp, final_fc = final_fc, cv_err = cv_err, init = init, lambda = use_lambda, best = best),
          file.path(res_dir, paste0("obj_", nm, ".rds")))

  results[[nm]] <- list(
    n = n, h = h, m = m, start = start(y), end = end(y), lambda_est = lam, lambda = use_lambda,
    ndiffs = nd, nsdiffs = nsd, kpss_lvl = kpss_lvl, kpss_d1 = kpss_d1, lb_raw = lb_raw,
    auto_arima = capture.output(print(attr(cands, "auto_arima")))[1:3],
    auto_ets = attr(cands, "auto_ets")$method,
    acc = acc_df, best = best, best_test = best_test, lb_p = lb_p,
    lb_df = if (!is.null(lb)) lb$parameter else NA,
    final_summary = capture.output(print(fit_final)),
    final_method = if (!is.null(fit_final)) final_fc$method else best,
    final_table = data.frame(Periode = as.character(round(time(final_fc$mean), 2)),
                             Prevision = as.numeric(final_fc$mean),
                             Bas80 = as.numeric(final_fc$lower[, 1]), Haut80 = as.numeric(final_fc$upper[, 1]),
                             Bas95 = as.numeric(final_fc$lower[, 2]), Haut95 = as.numeric(final_fc$upper[, 2])),
    summary_y = summary(as.numeric(y))
  )
  cat("Ljung-Box p =", lb_p, "\n")
}

saveRDS(results, file.path(res_dir, "results.rds"))
cat("\nTerminé.\n")
