# Outils de mise en page du rapport : le texte est assemblé en HTML puis imprimé en PDF avec Chrome.
# Ce fichier est appelé par 05_rapport.R.
source(if (file.exists("00_chemins.R")) "00_chemins.R" else "code/00_chemins.R")
r <- readRDS(file.path(dir_res, "results.rds"))
O <- lapply(setNames(names(r), names(r)), function(k) diagnostic_series(readRDS(file.path(dir_res, paste0("obj_", k, ".rds")))))

fmt  <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " "))
fmtp <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "< 0,001", formatC(p, format = "f", digits = 3, decimal.mark = ",")))
pct  <- function(x) paste0(formatC(100 * x, format = "f", digits = 0), " %")
p_expr <- function(p) if (p < 0.001) "p < 0,001" else paste0("p = ", fmtp(p))
shapiro_p <- function(nm) shapiro.test(as.numeric(na.omit(residuals(O[[nm]]$final_fc))))$p.value
param <- function(nm, key, d = 2) fmt(O[[nm]]$final_fc$model$par[[key]], d)
test_me <- function(nm, mod) mean(O[[nm]]$test - O[[nm]]$fcs[[mod]]$mean)
fc_range <- function(nm, i, d = 2) paste(fmt(range(r[[nm]]$final_table$Prevision[i]), d), collapse = " et ")
esc  <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

H <- character(); fig_no <- 0; tab_no <- 0
add  <- function(...) H <<- c(H, paste0(...))
P    <- function(...) add("<p>", esc(paste0(...)), "</p>")
h1   <- function(t) add("<h1>", esc(t), "</h1>")
h2   <- function(t) add("<h2>", esc(t), "</h2>")
newpage <- function() add("<div class='pb'></div>")
UL   <- function(...) add("<ul>", paste0("<li>", esc(c(...)), "</li>", collapse = ""), "</ul>")
OL   <- function(...) add("<ol>", paste0("<li>", esc(c(...)), "</li>", collapse = ""), "</ol>")
RET  <- function(...) add("<p class='ret'>", esc(paste0(...)), "</p>")
FIG  <- function(f, cap, w = 100) {
  fig_no <<- fig_no + 1
  add("<figure><img src='../figures/", f, "' style='width:", w, "%'><figcaption><span>Figure ", fig_no, ".</span> ", esc(cap), "</figcaption></figure>")
  invisible(fig_no)
}
TAB <- function(df, cap, hl = NULL, align = NULL, widths = NULL, small = FALSE) {
  tab_no <<- tab_no + 1
  if (is.null(align)) align <- c("l", rep("r", ncol(df) - 1))
  al <- c(l = "left", r = "right", c = "center")[align]
  head <- paste0("<tr>", paste0("<th style='text-align:", al, if (!is.null(widths)) paste0(";width:", widths) else "", "'>", esc(names(df)), "</th>", collapse = ""), "</tr>")
  rows <- vapply(seq_len(nrow(df)), function(i) paste0("<tr", if (i %in% hl) " class='hl'" else "", ">",
    paste0("<td style='text-align:", al, ifelse(al == "right", ";white-space:nowrap", ""), "'>", esc(as.character(unlist(df[i, ]))), "</td>", collapse = ""), "</tr>"), "")
  add("<div class='tab", if (small) " small" else "", "'><div class='cap'><span>Tableau ", tab_no, ".</span> ", esc(cap), "</div><table>", head, paste(rows, collapse = ""), "</table></div>")
  invisible(tab_no)
}
A <- function(nm) { a <- r[[nm]]$acc; a$Affichage <- model_labels(a$Affichage); a }
row_of <- function(nm, mod) { a <- A(nm); a[a$Modele == mod, ] }
acc_df <- function(nm, d) {
  a <- A(nm)
  data.frame(`Modèle` = a$Affichage, `RMSE` = fmt(a$RMSE, d), `MAE` = fmt(a$MAE, d), `MAPE (%)` = fmt(a$MAPE, 1),
             `MASE` = fmt(a$MASE, 2), `RMSE en VC` = fmt(a$`RMSE CV`, d), `Rang test` = a$rang_test, `Rang VC` = a$rang_cv,
             `Ljung-Box (p)` = fmtp(a$`LB p`), check.names = FALSE)
}
per_label <- function(nm, t) {
  m <- r[[nm]]$m
  if (nm == "goog200") return(paste("Séance", round(t)))
  if (m == 1) return(as.character(round(t)))
  yr <- floor(t + 1e-6); k <- round((t - yr) * m) + 1
  if (m == 4) paste0(yr, " T", k) else paste0(c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")[k], " ", yr)
}
fc_df <- function(nm, d) {
  f <- r[[nm]]$final_table
  data.frame(`Période` = sapply(as.numeric(f$Periode), function(t) per_label(nm, t)), `Prévision` = fmt(f$Prevision, d),
             `Borne basse 80 %` = fmt(f$Bas80, d), `Borne haute 80 %` = fmt(f$Haut80, d),
             `Borne basse 95 %` = fmt(f$Bas95, d), `Borne haute 95 %` = fmt(f$Haut95, d), check.names = FALSE)
}

css <- "
@page { size: A4; margin: 22mm 20mm 20mm 20mm;
  @bottom-center { content: counter(page); font-family: 'Charter', Georgia, serif; font-size: 9pt; color: #8A7F78; } }
@page :first { @bottom-center { content: none; } }
body { font-family: 'Charter', 'Iowan Old Style', Georgia, serif; font-size: 10.6pt; line-height: 1.45; color: #24211F; }
h1 { font-size: 17pt; font-weight: bold; color: #7B2D26; margin: 0 0 14px; padding-bottom: 6px; border-bottom: 2.2px solid #C9A27E; break-after: avoid; }
h2 { font-size: 12.5pt; font-weight: bold; color: #9A5B2E; margin: 18px 0 7px; break-after: avoid; }
ul, ol { margin: 2px 0 10px; padding-left: 22px; }
li { margin: 0 0 3px; text-align: justify; break-inside: avoid; }
p.ret { font-weight: bold; color: #5A2420; background: #F7F1EA; border: 0.8px solid #D8C3AE; padding: 6px 10px; margin: 10px 0 12px; text-align: left; }
p { text-align: justify; margin: 0 0 8px; orphans: 3; widows: 3; hyphens: auto; }
figure { margin: 10px 0 12px; text-align: center; break-inside: avoid; }
figure img { max-width: 100%; }
figcaption, .cap { font-size: 9.2pt; color: #4A4340; text-align: center; margin-top: 5px; font-style: italic; }
figcaption span, .cap span { font-style: normal; font-weight: bold; color: #7B2D26; text-decoration: underline; text-underline-offset: 2px; }
.tab { margin: 12px 0 18px; break-inside: avoid; }
.tab .cap { margin-bottom: 6px; }
table { border-collapse: collapse; margin: 0 auto; font-family: 'Charter', Georgia, serif; font-size: 9pt; color: #24211F; }
th { background: #F1EEEA; font-weight: bold; padding: 4px 7px; border: 0.8px solid #8C8580; vertical-align: middle; text-align: center !important; }
td { padding: 3px 7px; border: 0.8px solid #8C8580; vertical-align: middle; }
tr.hl td { font-weight: bold; background: #F7F3EE; }
.small table { font-size: 8.6pt; }
.pb { break-before: page; }
.references { break-inside: avoid; }
.forecast-section { break-inside: avoid; }
.cover { height: 245mm; display: flex; flex-direction: column; justify-content: center; text-align: center; }
.cover .t1 { font-size: 27pt; color: #7B2D26; font-weight: bold; }
.cover .t2 { font-size: 13.5pt; color: #5E5550; margin-top: 16px; }
.cover .t3 { font-size: 12pt; color: #9A5B2E; margin-top: 10px; }
.cover .t4 { font-size: 12pt; color: #24211F; margin-top: 60px; line-height: 1.8; }
"
write_pdf <- function(out_pdf) {
  ser <- "(?<![/\\w])(wmurders|austa|qcement|elecequip|debitcards|goog200)(?![\\w_])"
  H <- gsub(ser, "<b><i>\\1</i></b>", H, perl = TRUE)
  H <- gsub("y^λ", "y<sup>λ</sup>", H, fixed = TRUE)
  for (v in c("y_t", "y_T", "ε_t")) H <- gsub(v, paste0(substr(v, 1, 1), "<sub>", substr(v, 3, 3), "</sub>"), H, fixed = TRUE)
  H <- gsub("φ^h", "φ<sup>h</sup>", H, fixed = TRUE)
  html <- c("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><title>Prévision de séries temporelles</title><style>", css, "</style></head><body>", H, "</body></html>")
  f <- file.path(dir_res, "rapport.html"); writeLines(html, f, useBytes = TRUE)
  if (Sys.getenv("HTML_ONLY") == "1") { cat("HTML :", f, "\n"); return(invisible(f)) }
  # navigateur utilisé pour l'impression en PDF (Chrome, Chromium ou Edge)
  cands <- c("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
             "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
             "C:/Program Files/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
             Sys.which(c("google-chrome", "chromium", "chromium-browser")))
  chrome <- cands[nzchar(cands) & file.exists(cands)][1]
  if (is.na(chrome)) stop("Chrome, Chromium ou Edge est nécessaire pour produire le PDF.")
  candidate <- tempfile("rapport-", tmpdir = dirname(out_pdf), fileext = ".pdf")
  profile <- tempfile("tp2-chrome-")
  on.exit(unlink(profile, recursive = TRUE), add = TRUE)
  system2(chrome, c("--headless", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
                    paste0("--user-data-dir=", shQuote(profile)),
                    paste0("--print-to-pdf=", shQuote(candidate)), shQuote(paste0("file://", f))), stdout = FALSE, stderr = FALSE)
  if (!file.exists(candidate) || file.info(candidate)$size == 0) stop("L'impression PDF a échoué ; le PDF précédent est conservé.")
  if (!file.copy(candidate, out_pdf, overwrite = TRUE)) stop("Impossible de remplacer le PDF.")
  unlink(candidate)
  cat("PDF :", out_pdf, "\n")
}
