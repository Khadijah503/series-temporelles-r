# Texte du rapport et création du PDF (rapport/Rapport_TP2_Forecasting.pdf).
# Les chiffres sont lus dans resultats/ (results.rds, obj_<série>.rds) ou viennent de 04_verifications.R.
source(if (file.exists("03_mise_en_page.R")) "03_mise_en_page.R" else "code/03_mise_en_page.R")
AUTEURS <- c("Khadidiatou DIOME", "Wael AKIL")

R <- function(nm, mod, col = "RMSE", d = 3) fmt(row_of(nm, mod)[[col]], d)
nf <- function() fig_no + 1; cf <- function() fig_no; nt <- function() tab_no + 1
rk <- function(x) gsub(".", ",", as.character(x), fixed = TRUE)
ft <- function(nm, i, col = "Prevision", d = 2) fmt(r[[nm]]$final_table[[col]][i], d)
TAB_ACC <- function(nm, d, cap) {
  a <- A(nm); df <- acc_df(nm, d); df$`Ljung-Box (p)` <- NULL
  df$`Rang test` <- rk(df$`Rang test`); df$`Rang VC` <- rk(df$`Rang VC`)
  TAB(df, cap, hl = which(a$Modele == r[[nm]]$best), small = TRUE)
}

# ------------------------------------------------------------------ couverture
add("<div class='cover'><div class='t1'>Prévision de séries temporelles</div>",
    "<div class='t2'>Recherche du meilleur modèle de prévision pour six séries</div>",
    "<div class='t3'>TP 2, Séries temporelles</div>",
    if (length(AUTEURS)) paste0("<div class='t4'>", paste(esc(AUTEURS), collapse = "<br>"), "</div>") else "",
    "</div>")
newpage()

# ------------------------------------------------------------------ 1. objectif
h1("1. Objectif du travail")
P("Le TP porte sur six séries temporelles du package R fpp2. Pour chaque série, on nous donne un horizon h, c'est-à-dire le nombre de valeurs à prévoir. Le but est de trouver le modèle qui prévoit le mieux ces h valeurs. Le tableau ", nt(), " présente les séries.")
nms <- c("wmurders", "austa", "qcement", "elecequip", "debitcards", "goog200")
TAB(data.frame(
  `Série` = nms,
  Contenu = c("Taux annuel de meurtres de femmes aux États-Unis, pour 100 000 habitants",
              "Nombre annuel de visiteurs internationaux en Australie, en millions",
              "Production trimestrielle de ciment Portland en Australie, en millions de tonnes",
              "Indice mensuel des nouvelles commandes d'équipements électriques dans la zone euro (base 100 en 2005)",
              "Montant mensuel des paiements par carte de débit en Islande, en millions de couronnes",
              "Cours de clôture journalier de l'action Google sur 200 séances à partir du 25 février 2013"),
  `Fréquence` = c("annuelle", "annuelle", "trimestrielle", "mensuelle", "mensuelle", "journalière"),
  `Période` = c("1950 à 2004", "1980 à 2015", "1956 T1 à 2014 T1", "janv. 1996 à mars 2012", "janv. 2000 à août 2013", "séances 1 à 200"),
  n = sapply(nms, function(k) r[[k]]$n), h = sapply(nms, function(k) r[[k]]$h), check.names = FALSE),
  "Les six séries étudiées et l'horizon de prévision demandé", align = c("l", "l", "l", "l", "r", "r"),
  widths = c("13%", "45%", "12%", "17%", "6%", "5%"))
P("Pour chaque série, nous avons suivi les étapes suivantes.")
OL("Explorer la série pour repérer la tendance, la saisonnalité et l'évolution de la variance.",
   "La transformer si besoin, la rendre stationnaire, puis lire l'ACF et la PACF.",
   "Comparer plusieurs modèles sur une période de test et en validation croisée.",
   "Vérifier les résidus du modèle retenu.",
   "Donner la prévision avec ses intervalles de confiance.")

# ------------------------------------------------------------------ 2. démarche
h1("2. Méthode")
h2("2.1 Exploration")
P("Nous traçons d'abord la série. Pour les séries saisonnières, nous ajoutons deux graphiques.")
UL("Le graphique saisonnier, où chaque année est une courbe. Il montre les mois ou trimestres forts et faibles.",
   "La décomposition STL, qui sépare la série en tendance, saisonnalité et reste.")
P("Ces graphiques servent à choisir entre une structure additive et une structure multiplicative. Ce choix nous revient, R ne le fait pas à notre place. Pour décider, nous regardons si l'écart entre les saisons hautes et basses change quand le niveau de la série monte.")
UL("Si l'amplitude saisonnière reste constante, on prend une structure additive.",
   "Si elle augmente avec le niveau de la série, on prend une structure multiplicative. Dans ce cas, la saisonnalité agit comme un pourcentage du niveau.")
P("Quand le choix n'est pas évident, nous testons les deux versions et laissons la comparaison des prévisions trancher.")
h2("2.2 Transformation et stationnarité")
P("Si la variance augmente avec le niveau, nous appliquons une transformation de Box-Cox, qui remplace y par (y^λ − 1)/λ, ou par log(y) si λ = 0. Un λ proche de 1 revient à ne rien transformer, un λ proche de 0 revient au logarithme. Les modèles sont estimés sur la série transformée, puis R applique la transformation inverse pour redonner les prévisions dans l'unité d'origine.")
P("Pour choisir λ, nous utilisons la méthode de Guerrero, qui n'a pas été vue en cours. Elle coupe la série en sous-périodes et choisit le λ qui rend la variance la plus stable d'une sous-période à l'autre.")
P("Les modèles ARMA demandent une série stationnaire, c'est-à-dire de moyenne et de variance constantes. Pour l'obtenir, on différencie la série.")
UL("La différenciation simple retire la tendance.",
   "La différenciation saisonnière retire la saisonnalité.",
   "Le test KPSS indique si c'est suffisant. Son hypothèse nulle est la stationnarité, rejetée à 5 % quand la statistique dépasse 0,463.")
P("Concrètement, nous faisons le test KPSS sur la série brute, puis après chaque différenciation, et nous nous arrêtons dès qu'il ne rejette plus la stationnarité. Il ne faut pas différencier plus que nécessaire, car chaque différenciation ajoute du bruit à la série.")
h2("2.3 Lecture de l'ACF et de la PACF")
P("Sur la série stationnaire, nous regardons toujours l'ACF et la PACF ensemble. L'ACF mesure la corrélation de la série avec son passé, la PACF la même chose mais en retirant l'effet des valeurs intermédiaires. Une barre est significative quand elle sort des bandes de confiance en pointillés. On dit qu'une fonction s'annule quand ses barres rentrent dans les bandes après les premières valeurs, et qu'elle décroît quand ses barres diminuent petit à petit.")
UL("Si l'ACF décroît vers 0 et que la PACF s'annule, on part sur un modèle AR.",
   "Si la PACF décroît vers 0 et que l'ACF s'annule, on part sur un modèle MA.",
   "Si les deux décroissent, on part sur un ARMA.",
   "Si les deux sont nulles, la série est un bruit blanc.")
P("Nous comparons ensuite cette lecture avec le modèle choisi par la fonction auto.arima de R. Elle essaie toutes les combinaisons d'ordres AR et MA, saisonniers ou non, et garde celle qui a le plus petit AICc. L'AICc mesure l'ajustement du modèle mais pénalise les modèles qui ont trop de paramètres. Si notre lecture et le choix de R vont dans le même sens, le modèle est plus convaincant.")
h2("2.4 Modèles testés")
P("Nous testons trois familles de modèles.")
UL("Les méthodes simples, qui servent de référence. Ce sont la moyenne, le naïf (dernière valeur), le naïf saisonnier (valeur de la même période l'année d'avant) et le drift (on prolonge la pente moyenne). Un modèle plus complexe doit faire mieux qu'elles.",
   "Les lissages exponentiels. Le SES a un paramètre α entre 0 et 1, qu'il faut éviter de prendre égal à 0 (on ignore les nouvelles données) ou à 1 (on retrouve le naïf). Holt ajoute une tendance (β), qu'on peut amortir (φ). Holt-Winters prend en compte tout à la fois, le niveau, la tendance et la saisonnalité (γ), en additif ou en multiplicatif.",
   "Les modèles ARIMA et SARIMA, choisis comme expliqué plus haut.")
P("Nous ne fixons pas les paramètres à la main. R les estime par maximum de vraisemblance, c'est-à-dire qu'il choisit les valeurs qui collent le mieux aux données. Notre rôle est de vérifier ensuite qu'ils sont cohérents, par exemple que α n'est pas collé à 0 ou à 1. Pour la tendance amortie, φ est compris entre 0 et 1 et la pente est multipliée par φ à chaque période. La tendance s'aplatit donc au lieu de continuer à l'infini.")
P("Les lissages se notent aussi ETS avec trois lettres, pour l'erreur, la tendance et la saisonnalité (A additif, M multiplicatif, N absent, Ad amorti). Par exemple, ETS(M,A,M) est le Holt-Winters multiplicatif. Pour les séries saisonnières, nous testons aussi STL + ETS et STL + ARIMA. La saisonnalité est alors prolongée telle quelle et la série désaisonnalisée est prévue par un ETS ou un ARIMA. Quand deux modèles donnent exactement la même prévision, ils sont sur une seule ligne dans les tableaux.")
h2("2.5 Comparaison des modèles")
P("Nous divisons chaque série en deux parties.")
UL("L'apprentissage, sur lequel on estime les modèles.",
   "Le test, qui contient les h dernières valeurs. On compare la prévision de chaque modèle aux vraies valeurs.")
P("Par exemple, pour wmurders, les modèles sont estimés sur 1950 à 1999, puis ils prévoient 2000 à 2004 et nous comparons ces prévisions aux taux réellement observés. Le test a la même longueur que l'horizon demandé, pour juger les modèles dans les mêmes conditions que la vraie prévision.")
P("Pour mesurer l'erreur sur le test, nous utilisons quatre indicateurs.")
UL("La RMSE. Pour chaque point du test, l'erreur est la valeur réelle moins la prévision. On met ces erreurs au carré, on fait la moyenne puis on prend la racine. C'est notre critère principal, car elle est dans l'unité de la série et le carré pénalise fortement les grosses erreurs.",
   "La MAE, moyenne des erreurs en valeur absolue. Elle est moins sensible que la RMSE à une seule grosse erreur.",
   "La MAPE, erreur moyenne en pourcentage de la valeur réelle. Elle permet de comparer des séries d'unités différentes.",
   "La MASE, erreur divisée par celle du naïf. Une MASE inférieure à 1 veut dire que le modèle fait mieux que le naïf.")
P("Un seul test sur peu de points peut tromper, car un modèle peut être bon par chance sur cette période précise. Nous faisons donc aussi une validation croisée (VC), avec la fonction tsCV de R. Elle fonctionne ainsi.")
OL("On estime le modèle sur le début de la série seulement.",
   "On prévoit les h valeurs suivantes et on garde les erreurs.",
   "On ajoute une observation, on ré-estime le modèle et on prévoit de nouveau.",
   "On recommence jusqu'à la fin de la série, puis on calcule une RMSE sur toutes les erreurs obtenues.")
P("Au lieu d'une seule prévision, chaque modèle est donc jugé sur plusieurs dizaines de prévisions faites à des dates différentes. Le test représente la période la plus récente, la plus proche de ce qu'on veut prévoir, et la VC mesure la régularité du modèle dans le temps. Nous tenons compte des deux.")
P("Pour cela, nous classons les modèles par RMSE sur le test, puis par RMSE en VC, et nous additionnons les deux rangs. Le modèle retenu est celui qui a la plus petite somme. Par exemple, un modèle 1er sur le test et 3e en VC a un score de 4, et il passe devant un modèle 2e sur le test mais 5e en VC (score de 7). En cas d'égalité, le meilleur sur le test l'emporte.")
h2("2.6 Validation et prévision")
P("Une fois le modèle choisi, nous le ré-estimons sur toute la série, test compris, pour utiliser les données les plus récentes. Les résidus sont les erreurs du modèle sur les données qu'il a servi à estimer. Ils doivent être un bruit blanc, sinon il reste une structure que le modèle n'a pas captée. Nous vérifions trois points.")
UL("Aucune barre de l'ACF des résidus ne sort des bandes de confiance.",
   "Le test de Ljung-Box, qui teste plusieurs autocorrélations des résidus à la fois, donne p > 0,05. Son hypothèse nulle est l'absence d'autocorrélation.",
   "Le test de Shapiro-Wilk ne rejette pas la normalité des résidus, utilisée pour les intervalles de prévision.")
P("Nous donnons enfin la prévision avec ses intervalles à 80 % et 95 %. R les calcule à partir de la variance des erreurs du modèle, en supposant des erreurs normales. Ils s'élargissent avec l'horizon, car plus on prévoit loin, plus les erreurs s'accumulent. Tous les calculs sont faits sous R avec le package forecast.")
newpage()

sec <- 2; sub <- 0
SEC <- function(t) { sec <<- sec + 1; h1(paste0(sec, ". ", t)); sub <<- 0 }
SUB <- function(t) { sub <<- sub + 1; h2(paste0(sec, ".", sub, " ", t)) }

# ================================================================== wmurders
nm <- "wmurders"; x <- r[[nm]]
SEC("Série wmurders, meurtres de femmes aux États-Unis")
SUB("Exploration")
P("La série donne le taux annuel de meurtres de femmes aux États-Unis de 1950 à 2004 (55 valeurs). Nous devons prévoir 2005 à 2009, et 2000 à 2004 sert de test (zone grisée de la figure ", nf(), ").")
FIG("wmurders_01_serie.png", "Taux de meurtres de femmes aux États-Unis de 1950 à 2004. La zone grisée correspond aux années de test.")
P("Nous voyons trois phases. Le taux est stable vers 2,3 dans les années 1950, monte jusqu'à 4,49 en 1973 et 1974, reste vers 4 jusqu'au début des années 1990, puis baisse jusqu'à 2,59 en 2004. Il n'y a pas de saisonnalité (données annuelles) et les fluctuations ne grandissent pas avec le niveau, donc nous ne transformons pas la série. La difficulté est la tendance, qui change de sens.")
RET("En résumé, la série n'a pas de saisonnalité, sa tendance monte puis baisse, et elle ne demande pas de transformation.")
SUB("Stationnarité et ACF/PACF")
P(paste0("Le test KPSS donne ", fmt(x$kpss_lvl, 3), " sur la série brute, donc elle n'est pas stationnaire. Après une différenciation, la statistique vaut ", fmt(x$kpss_d1, 2), ", encore au-dessus de 0,463, et après deux elle tombe à ", fmt(O[[nm]]$kpss_stat, 3), ". Nous différencions donc deux fois (figure ", nf(), ")."))
FIG("wmurders_04_acf.png", "Série différenciée deux fois, avec son ACF et sa PACF.")
P("L'ACF s'annule très vite, seuls ses premiers termes sortent des bandes, alors que la PACF décroît progressivement vers 0. D'après la règle du cours, cela correspond à un modèle MA. L'AICc retient d'ailleurs un ARIMA(0,2,3), soit un MA d'ordre 3 sur la série différenciée deux fois.")
SUB("Comparaison des modèles")
P("Nous comparons les méthodes de référence, le SES, la méthode de Holt avec et sans amortissement, l'ETS automatique (ETS(M,A,N)) et l'ARIMA(0,2,3) (tableau ", nt(), ").")
TAB_ACC(nm, 3, "Précision des modèles sur le test et en validation croisée (VC). La ligne en gras est le modèle retenu.")
P(paste0("Sur le test, Holt amorti est le meilleur (RMSE ", R(nm, "Holt amorti"), "), devant l'ARIMA(0,2,3) (", R(nm, "ARIMA(0,2,3)"), ") et Holt (", R(nm, "Holt"), ")."))
FIG("wmurders_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P(paste0("La figure ", cf(), " montre que Holt et l'ETS prolongent trop la baisse et finissent sous les vraies valeurs, alors que l'ARIMA reste un peu trop haut. Holt amorti est entre les deux, avec une erreur moyenne presque nulle. En VC, la première prévision part de 1970 (21 premières années) et on avance d'un an à la fois, soit 34 dates de départ. La méthode naïve y est la meilleure (", R(nm, "Naïf", "RMSE CV"), "), mais elle est mauvaise sur le test car elle ne voit pas la baisse. Holt amorti est troisième en VC (", R(nm, "Holt amorti", "RMSE CV"), ") et obtient la meilleure somme des rangs, nous le retenons."))
SUB("Validation")
P("Sur toute la série, Holt amorti a pour paramètres α = 0,79, β = 0,20 et φ = 0,80. α n'est ni proche de 0 ni de 1, ce qui est correct, et φ = 0,80 éteint la tendance en quelques années.")
FIG("wmurders_06_residus.png", "Résidus de Holt amorti, avec leur ACF et leur histogramme.")
P(paste0("Les résidus n'ont pas de structure, aucune barre de l'ACF ne sort des bandes et le test de Ljung-Box donne p = ", fmtp(x$lb_p), ". Les résidus sont donc un bruit blanc. Ils sont aussi compatibles avec la loi normale (Shapiro-Wilk, p = 0,51), le modèle est valide."))
SUB("Prévision")
FIG("wmurders_07_prevision.png", "Prévision 2005 à 2009 avec Holt amorti, intervalles à 80 % et 95 %.")
P(paste0("Le modèle prévoit une baisse qui ralentit, de ", ft(nm, 1), " en 2005 à ", ft(nm, 5), " en 2009, avec un intervalle à 95 % de ", ft(nm, 5, "Bas95"), " à ", ft(nm, 5, "Haut95"), " en 2009."))
SUB("Bilan")
P("Pour wmurders, la tendance change de sens. Holt prolonge trop la baisse et le naïf l'ignore. Holt amorti est le meilleur compromis, avec les meilleurs résultats sur le test, un bon rang en VC et des résidus en bruit blanc.")
newpage()

# ================================================================== austa
nm <- "austa"; x <- r[[nm]]
SEC("Série austa, visiteurs internationaux en Australie")
SUB("Exploration")
P("La série compte les visiteurs internationaux en Australie de 1980 à 2015, en millions (36 valeurs). Nous prévoyons 8 ans, et 2008 à 2015 sert de test.")
FIG("austa_01_serie.png", "Visiteurs internationaux en Australie de 1980 à 2015. La zone grisée correspond aux années de test.")
P("La série a une tendance croissante très régulière, de 0,83 million en 1980 à 6,86 millions en 2015, avec seulement quelques courts paliers (2001 à 2003, 2007 à 2009). Il n'y a pas de saisonnalité et la variance ne dépend pas du niveau (λ de Box-Cox estimé à 1,04), donc pas de transformation.")
RET("En résumé, la série a une tendance croissante régulière, pas de saisonnalité, et elle ne demande pas de transformation.")
SUB("Stationnarité et ACF/PACF")
P(paste0("Le KPSS vaut ", fmt(x$kpss_lvl, 3), " sur la série brute et ", fmt(x$kpss_d1, 3), " après une différenciation. Une seule différenciation suffit (figure ", nf(), ")."))
FIG("austa_04_acf.png", "Série différenciée une fois (variations annuelles), avec son ACF et sa PACF.")
P("Les variations annuelles fluctuent autour d'une moyenne positive d'environ 0,17 million. L'ACF et la PACF sont toutes les deux nulles, aucune barre ne sort des bandes. Il n'y a donc ni partie AR ni partie MA, la série différenciée est un bruit blanc. L'AICc retient un ARIMA(0,1,0) avec drift, qui est exactement la méthode du drift.")
SUB("Comparaison des modèles")
P("Nous comparons la moyenne, le naïf, le drift, le SES, Holt avec et sans amortissement et l'ETS automatique (ETS(M,Ad,N)). Le SES donne la même prévision que le naïf car son α estimé est proche de 1 (tableau ", nt(), ").")
TAB_ACC(nm, 3, "Précision des modèles sur le test et en validation croisée (VC).")
P(paste0("Le drift est le meilleur sur le test (RMSE ", R(nm, "Drift"), ") et en VC (", R(nm, "Drift", "RMSE CV"), "). En VC, la première prévision part de 1995 (16 premières années), soit 20 dates de départ."))
FIG("austa_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P(paste0("Sur la figure ", cf(), ", Holt reste au-dessus des vraies valeurs presque tout le temps, tandis que Holt amorti et l'ETS freinent trop la tendance et sous-estiment 2015 de 0,85 et 1,28 million. Le drift a les plus petites erreurs. Nous retenons donc le drift."))
SUB("Validation")
P("Le drift estimé vaut 0,172 million de visiteurs par an (écart-type 0,032), la pente est donc significative.")
FIG("austa_06_residus.png", "Résidus du drift, avec leur ACF et leur histogramme.")
P(paste0("Aucune barre de l'ACF ne sort des bandes, le test de Ljung-Box donne p = ", fmtp(x$lb_p), " et Shapiro-Wilk ne rejette pas la normalité (p = 0,14). Le modèle est valide."))
SUB("Prévision")
FIG("austa_07_prevision.png", "Prévision 2016 à 2023 avec le drift, intervalles à 80 % et 95 %.")
P(paste0("La prévision passe de ", ft(nm, 1), " millions en 2016 à ", ft(nm, 8), " millions en 2023 (intervalle à 95 % de ", ft(nm, 8, "Bas95"), " à ", ft(nm, 8, "Haut95"), "). Ce modèle ne peut pas prévoir un choc extérieur sur le tourisme."))
SUB("Bilan")
P("Pour austa, les variations annuelles sont un bruit blanc autour d'une moyenne positive. Le drift est donc le modèle adapté, et les modèles plus complexes font moins bien.")
newpage()

# ================================================================== qcement
nm <- "qcement"; x <- r[[nm]]; ar <- A(nm)[grepl("^ARIMA", A(nm)$Modele), ]
SEC("Série qcement, production de ciment en Australie")
SUB("Exploration")
P("La série donne la production trimestrielle de ciment en Australie, en millions de tonnes, de 1956 T1 à 2014 T1 (233 valeurs). Nous prévoyons 8 trimestres, et les 8 derniers servent de test.")
FIG("qcement_01_serie.png", "Production trimestrielle de ciment de 1956 à 2014. La zone grisée correspond aux trimestres de test.")
P("La production passe d'environ 0,5 à 2,4 millions de tonnes par trimestre, avec quelques replis (début des années 1980, début des années 1990, 2000 à 2001). On voit aussi une saisonnalité dont l'amplitude semble augmenter (figure ", nf(), ").")
FIG("qcement_02_saison.png", "Graphique saisonnier, des années anciennes (clair) aux récentes (foncé).")
P("Le premier trimestre est le plus faible dans 97 % des années, et les courbes récentes sont plus pentues que les anciennes. La décomposition STL (figure ", nf(), ") le confirme.")
FIG("qcement_03_stl.png", "Décomposition STL en tendance, saisonnalité et reste.", 95)
P("L'amplitude saisonnière passe d'environ ±0,05 dans les années 1950 à environ −0,28 et +0,17 à la fin. La saisonnalité grandit donc avec le niveau, ce qui nous oriente vers une structure multiplicative. Nous testerons quand même les versions additive et multiplicative de Holt-Winters, ainsi qu'une transformation de Box-Cox.")
RET("En résumé, la série a une tendance croissante et une saisonnalité trimestrielle qui grandit avec le niveau, donc multiplicative.")
SUB("Transformation, stationnarité et ACF/PACF")
P(paste0("La méthode de Guerrero donne λ = ", fmt(x$lambda, 2), ", utilisé pour les modèles ARIMA, STL et un ETS transformé. Le KPSS de la série brute vaut ", fmt(x$kpss_lvl, 2), ". Après une différenciation saisonnière et une différenciation simple, il tombe à ", fmt(O[[nm]]$kpss_stat, 3), " (figure ", nf(), ")."))
FIG("qcement_04_acf.png", "Série transformée et différenciée (saisonnière et simple), avec son ACF et sa PACF.")
P(paste0("La série différenciée a une variance stable, la transformation a donc fonctionné. L'ACF s'annule vite, sauf un pic qui revient chaque année, et la PACF a des pics annuels qui décroissent vers 0. On a donc des valeurs significatives dans les deux, ce qui oriente vers un modèle mixte AR et MA. L'AICc retient un ", ar$Modele[1], ", qui mélange bien des termes AR et MA."))
SUB("Comparaison des modèles")
P("Nous comparons douze modèles, dont le naïf saisonnier, les trois Holt-Winters, l'ETS automatique (ETS(M,N,M)), les approches STL et le SARIMA (tableau ", nt(), ").")
TAB_ACC(nm, 3, "Précision des modèles sur le test et en validation croisée (VC).")
s1 <- row_of(nm, "STL + ARIMA"); b <- row_of(nm, x$best)
P(paste0("Les modèles saisonniers battent nettement les autres. Sur le test, STL + ARIMA est premier (", R(nm, "STL + ARIMA"), "), devant le Holt-Winters multiplicatif (", R(nm, x$best), ") et le SARIMA (", R(nm, ar$Modele[1]), ")."))
FIG("qcement_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P(paste0("Les quatre modèles suivent bien le creux du premier trimestre, et les écarts sont faibles sur 8 points. Pour départager les modèles, la VC part de 2000 T2 et avance d'un trimestre à la fois, soit 55 dates de départ. En VC, STL + ARIMA n'est que ", rk(s1$rang_cv), "e, alors que le Holt-Winters multiplicatif est premier (", R(nm, x$best, "RMSE CV"), "). Nous retenons donc le Holt-Winters multiplicatif, ce qui confirme notre choix multiplicatif fait sur les graphiques."))
SUB("Validation")
P("Sur toute la série, α = 0,75, β = 0,003 et γ proche de 0. α n'est ni 0 ni 1. β et γ presque nuls sont le résultat de l'estimation, pas un choix, et indiquent une pente et une saisonnalité quasi fixes. Le premier trimestre est environ 9,5 % sous le niveau moyen (coefficient 0,905).")
FIG("qcement_06_residus.png", "Résidus du Holt-Winters multiplicatif, avec leur ACF et leur histogramme.")
P(paste0("Les résidus sont centrés et normaux (Shapiro-Wilk, p = 0,80), mais quelques barres de l'ACF dépassent légèrement et le test de Ljung-Box donne p = ", fmtp(x$lb_p), ", juste sous 0,05. Il reste donc un peu d'autocorrélation, et les intervalles sont sans doute un peu trop étroits. Le SARIMA a des résidus plus proches d'un bruit blanc (p = ", fmtp(ar$`LB p`[1]), " sur l'apprentissage), mais il prévoit moins bien, donc nous gardons le Holt-Winters multiplicatif."))
SUB("Prévision")
FIG("qcement_07_prevision.png", "Prévision de 2014 T2 à 2016 T1 avec le Holt-Winters multiplicatif (vingt dernières années affichées).")
P(paste0("La prévision garde le profil saisonnier, entre ", ft(nm, 1), " et ", ft(nm, 3), " millions de tonnes aux trimestres 2 à 4 de 2014, avec un creux à ", ft(nm, 4), " début 2015 et ", ft(nm, 8), " début 2016."))
SUB("Bilan")
P("Pour qcement, la saisonnalité grandit avec le niveau, et le Holt-Winters multiplicatif est le plus régulier en VC. Le meilleur modèle sur le test n'est que moyen en VC, ce qui montre qu'il ne faut pas juger sur 8 points seulement.")
newpage()

# ================================================================== elecequip
nm <- "elecequip"; x <- r[[nm]]; ar <- A(nm)[grepl("^ARIMA", A(nm)$Modele), ]
SEC("Série elecequip, commandes d'équipements électriques")
SUB("Exploration")
P("La série est un indice mensuel des commandes d'équipements électriques dans la zone euro (base 100 en 2005), de janvier 1996 à mars 2012 (195 valeurs). Nous prévoyons 24 mois, et avril 2010 à mars 2012 sert de test.")
FIG("elecequip_01_serie.png", "Indice des commandes d'équipements électriques de 1996 à 2012. La zone grisée correspond aux mois de test.")
P("Il n'y a pas de tendance régulière mais un cycle économique, avec un maximum fin 2000, une baisse jusqu'en 2003, une remontée jusqu'en 2008 puis une forte chute en 2009 (crise financière). La moyenne annuelle passe de 112,9 en 2007 à 81,8 en 2009. La saisonnalité est aussi très marquée (figure ", nf(), ").")
FIG("elecequip_02_saison.png", "Graphique saisonnier, des années anciennes (clair) aux récentes (foncé).")
P("Août est le mois le plus bas dans 15 années sur 16 (moyenne 79 contre 96 en général), et mars, juin, septembre et décembre sont des pics (entre 103 et 107). Les courbes sont à peu près parallèles, donc l'amplitude ne dépend pas du niveau. La décomposition STL (figure ", nf(), ") le confirme.")
FIG("elecequip_03_stl.png", "Décomposition STL en tendance, saisonnalité et reste.", 95)
P("La tendance montre bien les deux cycles, et la saisonnalité garde la même amplitude (entre −17 et +13). Nous choisissons donc une structure additive, sans transformation. Le reste est fortement négatif en 2009, à cause de la crise.")
RET("En résumé, la série n'a pas de tendance régulière mais suit un cycle économique, avec une saisonnalité mensuelle forte et constante, donc additive.")
SUB("Stationnarité et ACF/PACF")
P(paste0("Le KPSS vaut ", fmt(x$kpss_lvl, 3), ". Après une différenciation saisonnière, l'ACF reste proche de 1 et décroît très lentement, il reste donc une tendance. Nous ajoutons une différenciation simple, et le KPSS tombe à ", fmt(O[[nm]]$kpss_stat, 3), " (figure ", nf(), ")."))
FIG("elecequip_04_acf.png", "Série différenciée (saisonnière et simple), avec son ACF et sa PACF.")
P(paste0("L'ACF décroît vite vers 0 et ne garde qu'un pic annuel, tandis que la PACF a quelques termes significatifs au début puis devient nulle. Une ACF qui décroît vers 0 et une PACF qui s'annule indiquent un modèle AR, et le pic annuel de l'ACF une partie MA saisonnière. L'AICc retient un ", ar$Modele[1], ", c'est-à-dire un AR(3) avec un MA saisonnier."))
SUB("Comparaison des modèles")
P("Nous comparons les méthodes de référence, les Holt-Winters, l'ETS automatique (ETS(M,Ad,M)), les approches STL et le SARIMA (tableau ", nt(), ").")
TAB_ACC(nm, 2, "Précision des modèles sur le test et en validation croisée (VC).")
P(paste0("Sur le test, le Holt-Winters additif est premier (", R(nm, "Holt-Winters additif", d = 2), ") devant STL + ETS (", R(nm, x$best, d = 2), "). Le naïf fait mieux que le SARIMA et le naïf saisonnier, car le niveau a beaucoup changé entre 2009 et 2010."))
FIG("elecequip_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P(paste0("Les deux meilleurs suivent bien la saisonnalité. STL + ETS est un peu trop bas (erreur moyenne d'environ 5 points), et le Holt-Winters additif finit trop haut (11 points d'écart le dernier mois) car sa tendance n'est pas amortie. En VC, où la première prévision part d'avril 2006 et où l'on avance d'un mois à la fois (71 dates de départ), le classement s'inverse. Le Holt-Winters additif est parmi les pires (", R(nm, "Holt-Winters additif", "RMSE CV", 2), ") alors que STL + ETS est troisième (", R(nm, x$best, "RMSE CV", 2), "). La figure ", nf(), " montre pourquoi."))
FIG("elecequip_08_cv.png", "RMSE des prévisions à 24 mois selon la date de départ de la prévision.")
P("Pour les prévisions faites pendant la chute de 2009, l'erreur du Holt-Winters additif dépasse 80 points, car il prolonge la chute sur deux ans. Celle de STL + ETS reste deux fois plus faible grâce à sa tendance amortie. La moyenne n'est pas touchée car elle n'extrapole rien, ce qui explique son bon score en VC. STL + ETS a la meilleure somme des rangs et nous le retenons.")
SUB("Validation")
P("La série désaisonnalisée est modélisée par un ETS(A,Ad,N), c'est-à-dire Holt amorti, avec α = 0,40, β = 0,25 et φ = 0,80. α n'est ni proche de 0 ni de 1, et la tendance s'éteint en environ un an.")
FIG("elecequip_06_residus.png", "Résidus de STL + ETS, avec leur ACF et leur histogramme.")
P(paste0("Les résidus sont centrés et normaux (Shapiro-Wilk, p = 0,16), mais trois barres de l'ACF sortent des bandes et le test de Ljung-Box donne p = ", fmtp(x$lb_p), ". Une partie du cycle économique n'est donc pas captée, ce qui est normal pour un modèle sans variables externes. Les intervalles sont à lire avec prudence."))
SUB("Prévision")
FIG("elecequip_07_prevision.png", "Prévision d'avril 2012 à mars 2014 avec STL + ETS (dix dernières années affichées).")
P(paste0("La prévision reste autour de ", fmt(mean(r[[nm]]$final_table$Prevision), 1), " en moyenne avec le profil saisonnier, par exemple ", ft(nm, 5, d = 1), " en août 2012 et ", ft(nm, 9, d = 1), " en décembre 2012. L'intervalle à 95 % va de ", ft(nm, 24, "Bas95", 1), " à ", ft(nm, 24, "Haut95", 1), " en mars 2014."))
SUB("Bilan")
P("Pour elecequip, le meilleur modèle du test (Holt-Winters additif) est très fragile en cas de retournement du cycle. STL + ETS, avec une saisonnalité stable et une tendance amortie, est à la fois précis et robuste.")
newpage()

# ================================================================== debitcards
nm <- "debitcards"; x <- r[[nm]]; ar <- A(nm)[grepl("^ARIMA", A(nm)$Modele), ]
SEC("Série debitcards, paiements par carte de débit en Islande")
SUB("Exploration")
P("La série donne le montant mensuel des paiements par carte de débit en Islande, en millions de couronnes, de janvier 2000 à août 2013 (164 valeurs). Nous prévoyons 24 mois, et septembre 2011 à août 2013 sert de test.")
FIG("debitcards_01_serie.png", "Paiements par carte de débit en Islande de 2000 à 2013. La zone grisée correspond aux mois de test.")
P("La série augmente fortement (moyenne annuelle de 8,7 en 2000 à 18,1 en 2007), marque une pause en 2008 avec la crise bancaire, puis repart plus lentement (21,7 en 2012). On voit un pic chaque fin d'année qui grandit avec le temps (figure ", nf(), ").")
FIG("debitcards_02_saison.png", "Graphique saisonnier, des années anciennes (clair) aux récentes (foncé).")
P("Décembre est le mois le plus élevé chaque année, janvier et février les plus faibles, avec un second point haut en juillet et août. L'écart entre le mois le plus fort et le plus faible passe de 4,5 en 2000 à 9,5 en 2011. La décomposition STL (figure ", nf(), ") le confirme.")
FIG("debitcards_03_stl.png", "Décomposition STL en tendance, saisonnalité et reste.", 95)
P("Le pic saisonnier de décembre passe d'environ 3,4 à 4,6. Comme pour qcement, la saisonnalité grandit avec le niveau, ce qui nous oriente vers une structure multiplicative.")
RET("En résumé, la série a une tendance croissante qui ralentit après 2008 et une saisonnalité mensuelle qui grandit avec le niveau, donc multiplicative.")
SUB("Transformation, stationnarité et ACF/PACF")
P(paste0("La méthode de Guerrero donne λ = ", fmt(x$lambda, 2), ", presque une transformation logarithmique. Le KPSS de la série brute vaut ", fmt(x$kpss_lvl, 2), " et tombe à ", fmt(O[[nm]]$kpss_stat, 3), " après une différenciation saisonnière et une simple (figure ", nf(), ")."))
FIG("debitcards_04_acf.png", "Série transformée et différenciée (saisonnière et simple), avec son ACF et sa PACF.")
P(paste0("La PACF a deux premiers termes forts puis s'annule, et l'ACF décroît vite vers 0 avec un pic annuel. Une ACF qui décroît vers 0 et une PACF qui s'annule après deux termes indiquent un AR d'ordre 2, et le pic annuel un MA saisonnier. L'AICc retient justement un ", ar$Modele[1], "."))
SUB("Comparaison des modèles")
P("Nous comparons onze modèles. L'ETS automatique est un ETS(M,A,M), c'est-à-dire le Holt-Winters multiplicatif (tableau ", nt(), ").")
TAB_ACC(nm, 3, "Précision des modèles sur le test et en validation croisée (VC).")
b <- row_of(nm, x$best); hd <- row_of(nm, "HW multiplicatif amorti"); sn <- row_of(nm, "Naïf saisonnier")
P(paste0("Les modèles multiplicatifs sont en tête sur le test, avec le Holt-Winters multiplicatif amorti (", R(nm, "HW multiplicatif amorti"), ") juste devant le Holt-Winters multiplicatif (", R(nm, x$best), "). Le SARIMA est nettement moins bon (", R(nm, ar$Modele[1]), ")."))
FIG("debitcards_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P(paste0("Les quatre modèles suivent bien les pics de décembre, mais surestiment un peu la série (erreur moyenne d'environ −0,75). En VC, qui part de septembre 2007 et avance d'un mois à la fois (71 dates de départ), le Holt-Winters multiplicatif est premier (", R(nm, x$best, "RMSE CV"), ") alors que la version amortie n'est que ", rk(hd$rang_cv), "e. Nous retenons donc le Holt-Winters multiplicatif, ", pct(1 - b$RMSE / sn$RMSE), " meilleur que le naïf saisonnier sur le test."))
SUB("Validation")
P("Les paramètres sont α = 0,38, β et γ proches de 0. Comme pour qcement, α n'est ni 0 ni 1, et β et γ presque nuls signifient une pente et une saisonnalité quasi fixes.")
FIG("debitcards_06_residus.png", "Résidus du Holt-Winters multiplicatif, avec leur ACF et leur histogramme.")
P(paste0("Les résidus sont normaux (Shapiro-Wilk, p = 0,30), mais plusieurs barres de l'ACF sortent des bandes et le test de Ljung-Box rejette le bruit blanc (p ", fmtp(x$lb_p), "). Le modèle ne capte pas tout, sans doute à cause de la rupture de 2008. Le SARIMA a le même problème (p = ", fmtp(ar$`LB p`[1]), " sur l'apprentissage), nous gardons donc le Holt-Winters multiplicatif, en sachant que ses intervalles sont probablement trop étroits."))
SUB("Prévision")
FIG("debitcards_07_prevision.png", "Prévision de septembre 2013 à août 2015 avec le Holt-Winters multiplicatif (dix dernières années affichées).")
P(paste0("La prévision garde le profil saisonnier, avec un pic de ", ft(nm, 4, d = 1), " en décembre 2013 et ", ft(nm, 16, d = 1), " en décembre 2014, un creux vers ", ft(nm, 6, d = 1), " en février 2014 et ", ft(nm, 24, d = 1), " en août 2015."))
SUB("Bilan")
P("Pour debitcards, la saisonnalité est multiplicative et les modèles qui en tiennent compte dominent. Le Holt-Winters multiplicatif est le plus régulier, avec une autocorrélation résiduelle qu'aucun candidat n'élimine.")
newpage()

# ================================================================== goog200
nm <- "goog200"; x <- r[[nm]]
SEC("Série goog200, cours de l'action Google")
SUB("Exploration")
P("La série donne le cours de clôture de l'action Google sur 200 séances à partir du 25 février 2013. Nous prévoyons 20 séances, et les séances 181 à 200 servent de test.")
FIG("goog200_01_serie.png", "Cours de l'action Google sur 200 séances. La zone grisée correspond aux séances de test.")
P("Le cours passe de 392,8 à 531,5 dollars, de façon irrégulière, avec un saut de 60,9 dollars entre les séances 165 et 166. Il n'y a pas de saisonnalité.")
RET("En résumé, le cours a une tendance croissante irrégulière, pas de saisonnalité et un saut brusque à la séance 166.")
SUB("Stationnarité et ACF/PACF")
P(paste0("Le KPSS vaut ", fmt(x$kpss_lvl, 2), " sur le cours et ", fmt(x$kpss_d1, 3), " sur les variations journalières. Une différenciation suffit (figure ", nf(), ")."))
FIG("goog200_04_acf.png", "Variations journalières du cours, avec leur ACF et leur PACF.")
P("L'ACF et la PACF sont nulles (à une barre marginale près), il n'y a donc ni AR ni MA. Les variations sont un bruit blanc et le cours suit une marche aléatoire. L'AICc retient un ARIMA(0,1,0), c'est-à-dire la méthode naïve.")
SUB("Comparaison des modèles")
P("Nous comparons la moyenne, le naïf, le drift, le SES (identique à l'ETS automatique) et Holt avec et sans amortissement (tableau ", nt(), ").")
TAB_ACC(nm, 2, "Précision des modèles sur le test et en validation croisée (VC).")
P(paste0("Le drift est le meilleur sur le test (", R(nm, "Drift", d = 2), ") et en VC (", R(nm, "Drift", "RMSE CV", 2), "), juste devant Holt."))
FIG("goog200_05_test.png", "Prévisions des quatre meilleurs modèles sur la période de test (valeurs réelles en noir).")
P("Pendant le test, le cours monte de 505 à 531 dollars. Le naïf et le SES prévoient un cours constant et sous-estiment de plus en plus, alors que le drift suit la hausse moyenne. En VC, qui part de la séance 121 et avance d'une séance à la fois (79 dates de départ), les écarts entre les cinq premiers modèles sont faibles (27,9 à 29,8), donc aucun modèle ne fait vraiment mieux qu'une marche aléatoire. Les MASE sont supérieures à 1 car elles comparent une erreur à 20 séances à l'erreur naïve à un pas. Nous retenons le drift.")
SUB("Validation")
P("Le drift vaut 0,70 dollar par séance (écart-type 0,44), il n'est donc pas significatif à 5 %.")
FIG("goog200_06_residus.png", "Résidus du drift, avec leur ACF et leur histogramme.")
P(paste0("Aucune barre de l'ACF ne sort des bandes et le test de Ljung-Box donne p = ", fmtp(x$lb_p), ", les résidus sont un bruit blanc. En revanche, Shapiro-Wilk rejette la normalité à cause du saut de la séance 166, donc les intervalles sous-estiment sans doute le risque de fortes variations."))
SUB("Prévision")
FIG("goog200_07_prevision.png", "Prévision des séances 201 à 220 avec le drift (100 dernières séances affichées).")
P(paste0("La prévision va de ", ft(nm, 1, d = 1), " à ", ft(nm, 20, d = 1), " dollars, avec un intervalle à 95 % de ", ft(nm, 20, "Bas95", 1), " à ", ft(nm, 20, "Haut95", 1), " à la séance 220. L'incertitude est bien plus grande que la hausse prévue."))
SUB("Bilan")
P("Pour goog200, le cours suit une marche aléatoire. Les modèles complexes n'apportent rien et le drift est le meilleur choix.")
newpage()

# ================================================================== synthèse
SEC("Synthèse")
P("Le tableau ", nt(), " résume les modèles retenus et les compare à la meilleure méthode simple (moyenne, naïf, naïf saisonnier ou drift) sur le test.")
simple <- c("Moyenne", "Naïf", "Naïf saisonnier", "Drift")
syn <- do.call(rbind, lapply(nms, function(k) {
  a <- A(k); b <- row_of(k, r[[k]]$best); s <- a[a$Modele %in% simple, ]; s <- s[which.min(s$RMSE), ]
  d <- if (k %in% c("elecequip", "goog200")) 2 else 3
  data.frame(`Série` = k, h = r[[k]]$h, `Modèle retenu` = b$Affichage, `RMSE test` = fmt(b$RMSE, d),
             `Meilleure méthode simple` = s$Affichage, `Sa RMSE` = fmt(s$RMSE, d),
             `Gain` = if (s$Modele == b$Modele) "" else pct(1 - b$RMSE / s$RMSE),
             `Rang test` = rk(b$rang_test), `Rang VC` = rk(b$rang_cv), `Ljung-Box (p)` = fmtp(r[[k]]$lb_p), check.names = FALSE)
}))
TAB(syn, "Modèles retenus pour chaque série. La p-valeur de Ljung-Box porte sur les résidus du modèle estimé sur toute la série.",
    align = c("l", "r", "l", "r", "l", "r", "r", "r", "r", "r"), small = TRUE)
P("Il n'y a pas de modèle meilleur pour toutes les séries, le bon choix dépend de la structure de chaque série. Quand les variations sont un bruit blanc (austa, goog200), le drift est le meilleur. Quand la saisonnalité grandit avec le niveau (qcement, debitcards), le Holt-Winters multiplicatif gagne, avec 28 % et 45 % d'erreur en moins que le naïf saisonnier. Quand la tendance change de sens (wmurders, elecequip), les modèles à tendance amortie sont les plus sûrs.")
P("La validation croisée a changé notre choix pour qcement, elecequip et debitcards. Pour elecequip, elle a montré que le meilleur modèle du test était très fragile. Les ARIMA sont souvent proches des meilleurs, mais jamais retenus.")
P("Notre travail a aussi des limites. Les tests sont courts (5 points pour wmurders), trois modèles gardent un peu d'autocorrélation dans leurs résidus (qcement, elecequip, debitcards) et les modèles univariés ne prévoient pas les chocs extérieurs. On pourrait améliorer les prévisions en ajoutant des variables explicatives ou en combinant plusieurs modèles.")
newpage()

# ================================================================== annexe
h1("Annexe. Tableaux des prévisions")
for (k in nms) {
  d <- if (k %in% c("elecequip", "goog200")) 2 else 3
  TAB(fc_df(k, d), paste0("Série ", k, ", prévision à h = ", r[[k]]$h, " avec le modèle ", row_of(k, r[[k]]$best)$Affichage, "."), small = TRUE)
}
write_pdf(file.path(dir_rap, "Rapport_TP2_Forecasting.pdf"))
