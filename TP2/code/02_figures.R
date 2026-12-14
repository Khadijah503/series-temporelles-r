# Figures du rapport, à partir des résultats enregistrés par 01_analyse.R.
# Les images sont écrites dans figures/ (environ une minute).
source(if (file.exists("00_chemins.R")) "00_chemins.R" else "code/00_chemins.R")
library(grid)
out_dir <- dir_fig; res_dir <- dir_res
if (nzchar(Sys.getenv("ONLY_FIGURES")) && !grepl("^[0-9]{2}(,[0-9]{2})*$", Sys.getenv("ONLY_FIGURES")))
  stop("ONLY_FIGURES doit être une liste telle que 05,08.")

ink <- "#33414A"; grid_c <- "#E6E9EB"; accent <- "#B5654A"
pal <- c("#B5654A", "#5E8C7E", "#7D6B9C", "#C49A3A", "#6C8EA8")
theme_soft <- theme_minimal(base_size = 10.5, base_family = "Helvetica Neue") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = grid_c, linewidth = 0.4),
        axis.line = element_line(colour = "#A7B0B5", linewidth = 0.4), axis.ticks = element_line(colour = "#A7B0B5"),
        axis.text = element_text(colour = "#5A666D"), axis.title = element_text(colour = "#4A565D"),
        legend.text = element_text(colour = "#4A565D"), legend.title = element_text(colour = "#4A565D"),
        strip.text = element_text(colour = ink, face = "bold", hjust = 0), plot.margin = margin(6, 10, 6, 6))
theme_set(theme_soft)
update_geom_defaults("line", list(colour = ink, linewidth = 0.45))

png_open <- function(f, w = 8, h = 3.9) agg_png(file.path(out_dir, f), width = w, height = h, units = "in", res = 170)
want_fig <- function(f) {
  only <- Sys.getenv("ONLY_FIGURES")
  !nzchar(only) || sub("^.*_([0-9]{2})_.*$", "\\1", f) %in% strsplit(only, ",")[[1]]
}
save_plot <- function(p, f, w = 8, h = 3.9) { if (!want_fig(f)) return(invisible(NULL)); png_open(f, w, h); print(p); dev.off() }
three_panel <- function(top, bl, br, f, h = 4.6) {
  if (!want_fig(f)) return(invisible(NULL))
  png_open(f, 8, h); grid.newpage()
  pushViewport(viewport(layout = grid.layout(2, 2, heights = unit(c(1.05, 1), "null"))))
  print(top, vp = viewport(layout.pos.row = 1, layout.pos.col = 1:2))
  print(bl, vp = viewport(layout.pos.row = 2, layout.pos.col = 1))
  print(br, vp = viewport(layout.pos.row = 2, layout.pos.col = 2))
  dev.off()
}
acf_gg <- function(x, type = "acf", lag.max = NULL, m = 1) {
  x <- na.omit(x)
  a <- if (type == "acf") Acf(x, plot = FALSE, lag.max = lag.max) else Pacf(x, plot = FALSE, lag.max = lag.max)
  df <- data.frame(lag = as.numeric(a$lag), v = as.numeric(a$acf)); df <- df[df$lag > 0, ]
  b <- qnorm(0.975) / sqrt(length(x))
  ggplot(df, aes(lag, v)) + geom_hline(yintercept = 0, colour = "#A7B0B5", linewidth = 0.4) +
    geom_segment(aes(xend = lag, yend = 0), colour = ink, linewidth = 0.6) +
    geom_hline(yintercept = c(-b, b), linetype = "dashed", colour = accent, linewidth = 0.45) +
    scale_x_continuous(breaks = if (m > 1) seq(m, max(df$lag), by = m) else seq(0, max(df$lag), by = 5)) +
    labs(x = "Décalage h", y = if (type == "acf") "ACF" else "PACF")
}
ts_line <- function(x, ylab = NULL) autoplot(x) + labs(x = NULL, y = ylab)
base_ts <- function(x, test_start = NULL, m = 1, ylab = NULL) {
  d <- data.frame(t = as.numeric(time(x)), v = as.numeric(x))
  g <- ggplot()
  if (!is.null(test_start)) g <- g + annotate("rect", xmin = test_start - 0.5 / m, xmax = max(d$t) + 0.5 / m,
                                              ymin = -Inf, ymax = Inf, fill = "#EEF1F2")
  g + geom_line(data = d, aes(t, v), colour = ink, linewidth = 0.45) + labs(x = NULL, y = ylab)
}

ylabs <- c(wmurders = "Taux pour 100 000 hab.", austa = "Visiteurs (millions)", qcement = "Production (Mt)",
           elecequip = "Indice (2005 = 100)", debitcards = "Montant (milliards ISK)", goog200 = "Cours de clôture (USD)")
mois <- c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")

for (nm in names(ylabs)) {
  if (!file.exists(file.path(res_dir, paste0("obj_", nm, ".rds")))) next
  o <- diagnostic_series(readRDS(file.path(res_dir, paste0("obj_", nm, ".rds"))))
  o$disp <- model_labels(o$disp)
  y <- o$y; m <- frequency(y); h <- length(o$test); n <- length(y)

  # 01 série complète, la zone grisée = période test
  p <- base_ts(y, time(o$test)[1], m, ylabs[[nm]])
  save_plot(p, paste0(nm, "_01_serie.png"))

  if (m > 1) {
    # 02 graphique saisonnier : années anciennes claires, récentes foncées
    sd_ <- data.frame(an = floor(as.numeric(time(y)) + 1e-6), per = as.numeric(cycle(y)), v = as.numeric(y))
    p <- ggplot(sd_, aes(per, v, group = an, colour = an)) + geom_line(linewidth = 0.45) +
      scale_colour_gradient(low = "#D3DBDE", high = "#2F4A55", name = "Année") +
      scale_x_continuous(breaks = 1:m, labels = if (m == 4) paste0("T", 1:4) else mois, expand = expansion(add = 0.2)) +
      labs(x = if (m == 4) "Trimestre" else "Mois", y = ylabs[[nm]]) +
      theme(legend.key.height = unit(0.5, "in"), legend.key.width = unit(0.12, "in"))
    save_plot(p, paste0(nm, "_02_saison.png"), h = 3.5)
    # 03 décomposition STL
    dec <- mstl(y)
    comp <- c("Série observée", "Tendance", "Saisonnalité", "Reste")
    dd <- data.frame(t = rep(as.numeric(time(y)), 4), v = as.numeric(dec[, 1:4]),
                     c = factor(rep(comp, each = length(y)), levels = comp))
    p <- ggplot(dd, aes(t, v)) + geom_line(colour = ink, linewidth = 0.4) +
      facet_grid(c ~ ., scales = "free_y", switch = "y") + labs(x = NULL, y = NULL) +
      theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90, face = "bold", colour = ink, hjust = 0.5))
    save_plot(p, paste0(nm, "_03_stl.png"), h = 5)
  }

  # 04 différences du candidat ARIMA comparé, identiques à celles commentées dans le rapport
  lm <- if (m > 1) 3 * m else min(20, floor(length(o$ydiff) / 3))
  three_panel(ts_line(o$ydiff, "Série différenciée"), acf_gg(o$ydiff, "acf", lm, m), acf_gg(o$ydiff, "pacf", lm, m),
              paste0(nm, "_04_acf.png"))

  # 05 comparaison sur la période test (4 meilleurs candidats)
  acc <- readRDS(file.path(res_dir, "results.rds"))[[nm]]$acc
  show <- head(acc$Modele, 4)
  win <- window(y, start = time(y)[max(1, n - h - 4 * max(m, 6))])
  p <- base_ts(win, time(o$test)[1], m, ylabs[[nm]])
  for (k in show) {
    fc <- o$fcs[[k]]$mean
    fd <- data.frame(t = as.numeric(time(fc)), v = as.numeric(fc), modele = o$disp[[k]])
    p <- p + geom_line(data = fd, aes(t, v, colour = modele), linewidth = 0.7)
  }
  p <- p + scale_colour_manual(values = setNames(pal[seq_along(show)], o$disp[show]), name = NULL) +
    theme(legend.position = "bottom") + guides(colour = guide_legend(ncol = 2))
  save_plot(p, paste0(nm, "_05_test.png"), h = 4.2)

  # 06 résidus du modèle retenu
  res <- residuals(o$final_fc)
  hist_p <- ggplot(data.frame(r = as.numeric(na.omit(res))), aes(r)) +
    geom_histogram(aes(y = after_stat(density)), bins = 20, fill = "#B9C7CC", colour = "white") +
    stat_function(fun = dnorm, args = list(mean = mean(res, na.rm = TRUE), sd = sd(res, na.rm = TRUE)), colour = accent, linewidth = 0.6) +
    labs(x = "Résidus", y = "Densité")
  three_panel(ts_line(res, "Résidus") + geom_hline(yintercept = 0, colour = "#A7B0B5", linewidth = 0.4),
              acf_gg(res, "acf", if (m == 12) 36 else if (m == 4) 16 else 15, m), hist_p, paste0(nm, "_06_residus.png"))

  # 07 prévision finale
  f <- o$final_fc
  fd <- data.frame(t = as.numeric(time(f$mean)), m = as.numeric(f$mean), l80 = as.numeric(f$lower[, 1]), u80 = as.numeric(f$upper[, 1]),
                   l95 = as.numeric(f$lower[, 2]), u95 = as.numeric(f$upper[, 2]))
  hist_d <- data.frame(t = as.numeric(time(y)), v = as.numeric(y))
  if (m > 1 || nm == "goog200") hist_d <- tail(hist_d, if (m == 12) 120 else if (m == 4) 80 else 100)
  p <- ggplot() + geom_ribbon(data = fd, aes(t, ymin = l95, ymax = u95), fill = "#DCE4E7") +
    geom_ribbon(data = fd, aes(t, ymin = l80, ymax = u80), fill = "#B4C4CA") +
    geom_line(data = hist_d, aes(t, v), colour = ink, linewidth = 0.45) +
    geom_line(data = fd, aes(t, m), colour = accent, linewidth = 0.75) + labs(x = NULL, y = ylabs[[nm]])
  save_plot(p, paste0(nm, "_07_prevision.png"))

  # 08 (elecequip) : erreur de validation croisée selon la date d'origine
  if (nm == "elecequip") {
    ks <- c("Holt-Winters additif", o$best, "Moyenne")
    d <- do.call(rbind, lapply(ks, function(k) {
      e <- o$cv_err[[k]]; r <- sqrt(rowMeans(e^2)); t <- as.numeric(time(y))
      data.frame(t = t, r = r, mod = o$disp[[k]])[rowSums(is.finite(e)) == h, ]
    }))
    p <- ggplot(d, aes(t, r, colour = mod)) + geom_line(linewidth = 0.7) +
      scale_colour_manual(values = setNames(pal[1:3], o$disp[ks]), name = NULL) +
      labs(x = "Date d'origine (24 mois observés ensuite)", y = "RMSE sur les 24 mois suivants") + theme(legend.position = "bottom")
    save_plot(p, paste0(nm, "_08_cv.png"), h = 3.6)
    write.csv(d, file.path(res_dir, "elecequip_cv_par_origine.csv"), row.names = FALSE)
  }
}
cat("Figures OK\n")
