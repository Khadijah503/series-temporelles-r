# TP 2 Séries temporelles : prévision de six séries

Khadidiatou DIOME et Wael AKIL

Le but du TP est de trouver, pour six séries du package R `fpp2`, le modèle qui donne la meilleure prévision sur un horizon h imposé. Le rendu est le rapport PDF dans [`rapport/`](rapport/Rapport_TP2_Forecasting.pdf). Le code R qui produit tous les calculs, les graphiques et le rapport est dans [`code/`](code/).

La consigne correspond au défi des six séries, diapositive 74 du cours « Exponential smoothing, ARIMA & SARIMA models » (page 73 du PDF). Le TP distinct sur `usmelec` en fin de cours n'est pas le sujet de ce rendu.

## Séries et modèles retenus

| Série | Contenu | h | Modèle retenu | RMSE sur le test |
|---|---|---|---|---|
| wmurders | Taux annuel de meurtres de femmes aux États-Unis | 5 | Holt amorti | 0,219 |
| austa | Visiteurs internationaux en Australie (millions, annuel) | 8 | Drift | 0,320 |
| qcement | Production trimestrielle de ciment en Australie | 8 | Holt-Winters multiplicatif, ETS(M,A,M) | 0,101 |
| elecequip | Commandes d'équipements électriques, zone euro (mensuel) | 24 | STL + ETS(A,Ad,N) | 6,58 |
| debitcards | Paiements par carte de débit en Islande (milliards ISK, mensuel) | 24 | Holt-Winters multiplicatif, ETS(M,A,M) | 1,085 |
| goog200 | Cours de clôture de l'action Google (200 séances) | 20 | Drift | 11,34 |

Pour `debitcards`, les valeurs sont en **milliards d'ISK**, malgré l'étiquette « million ISK » de la documentation `fpp2`. Les douze observations mensuelles de 2003 correspondent exactement aux montants en millions de la [publication originale de Statistics Iceland, page 6](https://hagstofas3bucket.hagstofa.is/hagstofan/media/public/c4a9d8e5-cda8-4b84-b984-744cfd7ec82b/pub_doc_iK6LMw8.pdf), divisés par 1 000. Les observations et calculs restent inchangés ; les unités des montants, RMSE, MAE et biais sont corrigées dans le rapport et les figures.

## Organisation du dossier

```
TP2/
├── README.md
├── enonce/
│   └── enonce_TP2.jpeg          photo de la consigne (séries et horizons)
├── rapport/
│   └── Rapport_TP2_Forecasting.pdf   le rapport rendu
├── code/
│   ├── 00_chemins.R             chemins du projet et packages, appelé par les autres scripts
│   ├── 01_analyse.R             tous les calculs (tests, modèles, comparaison, prévisions)
│   ├── 02_figures.R             graphiques du rapport
│   ├── 03_mise_en_page.R        mise en forme du rapport (tableaux, figures, style)
│   ├── 04_verifications.R       affiche les chiffres cités dans le texte
│   └── 05_rapport.R             texte du rapport et création du PDF
├── figures/                     graphiques PNG utilisés dans le rapport
└── resultats/
    ├── results.rds              tableau de précision et prévision finale de chaque série
    ├── obj_<série>.rds          objets R complets par série (modèles, prévisions, erreurs de VC)
    ├── elecequip_cv_par_origine.csv   erreur de VC selon la date de départ (elecequip)
    ├── verifications.txt            contrôle des chiffres, diagnostics et versions R/packages
    ├── verification_independante.txt   seconde vérification par ré-estimation des prévisions
    ├── revue_approfondie.txt          contrôle des interprétations et des références
    ├── reproductibilite.txt           ré-exécution complète et comparaison avec le rendu
    ├── discrepancies.txt             contrôle de l'unité de debitcards sur la source originale
    └── sortie_analyse.txt       sortie console de 01_analyse.R
```

Les figures sont nommées `<série>_<numéro>_<contenu>.png` :

| Numéro | Contenu |
|---|---|
| 01 | série complète, la période de test est grisée |
| 02 | graphique saisonnier (séries saisonnières) |
| 03 | décomposition STL (séries saisonnières) |
| 04 | série stationnarisée avec son ACF et sa PACF |
| 05 | prévisions des quatre meilleurs modèles sur le test |
| 06 | résidus du modèle retenu (série, ACF, histogramme) |
| 07 | prévision finale avec intervalles à 80 % et 95 % |
| 08 | erreur par origine sur les fenêtres complètes de 24 mois (elecequip seulement) |

## Démarche

Pour chaque série, on suit les mêmes étapes :

1. **Exploration** : tendance, saisonnalité, variance (graphique de la série, graphique saisonnier, STL).
2. **Transformation et stationnarité** : Box-Cox si la variance augmente avec le niveau (λ choisi par la méthode de Guerrero), différenciations simple et saisonnière, test KPSS.
3. **ACF et PACF** sur la série stationnaire pour orienter vers un AR, un MA ou un ARMA, comparé au modèle choisi par `auto.arima`.
4. **Comparaison des modèles** : méthodes simples (moyenne, naïf, naïf saisonnier, drift), lissages exponentiels (SES, Holt, Holt amorti, Holt-Winters additif et multiplicatif, ETS), ARIMA/SARIMA et STL. Les h dernières valeurs servent de test. On compare la RMSE sur le test et la RMSE en validation croisée (`tsCV`), et on retient le modèle qui a la plus petite somme des deux rangs.
5. **Validation** : le modèle retenu est ré-estimé sur toute la série, puis on contrôle ses résidus (ACF, Ljung-Box, Shapiro-Wilk).
6. **Prévision** à l'horizon h avec intervalles à 80 % et 95 %.

La finalisation conserve les prévisions et les choix de modèles enregistrés. Le rapport précise les limites de la comparaison : les scores de VC utilisent tous les pas disponibles ; les structures des candidats ARIMA/SARIMA et ETS directs, ainsi que λ, sont fixés sur l'apprentissage initial. Les méthodes STL refont leur décomposition et sélectionnent leur modèle non saisonnier à chaque origine. La comparaison ne constitue donc pas une validation indépendante de toute la sélection. Le test participe lui aussi au choix. Le signe `≈` regroupe des prévisions ponctuelles proches sur ce découpage ; les scores de la ligne concernent le premier modèle cité, sans équivalence affirmée des intervalles.

L'interprétation distingue les signaux possibles de sur-différenciation, l'absence de rejet d'un test et la preuve d'une hypothèse. Les limites des résidus et des intervalles sont explicitées pour chaque série. Les graphiques ACF/PACF et les statistiques citées utilisent les mêmes différences que le candidat ARIMA comparé.

## Relancer les calculs

Il faut R (version 4.3 ou plus récente) et les packages suivants :

```r
install.packages(c("fpp2", "urca", "ragg"))
```

Les scripts se lancent depuis **`TP2/`** (après `cd TP2` depuis la racine du dépôt), ou depuis `code/` en retirant le préfixe `code/` :

```bash
Rscript code/01_analyse.R       # une dizaine de minutes (validation croisée)
Rscript code/02_figures.R       # environ une minute
Rscript code/05_rapport.R       # crée rapport/Rapport_TP2_Forecasting.pdf
Rscript code/04_verifications.R # recalcule et vérifie les chiffres à partir des objets sauvegardés
```

Les résultats sont déjà enregistrés dans `resultats/`. Pour modifier seulement le texte ou les graphiques, il n'est donc pas nécessaire de relancer `01_analyse.R`. Pour refaire une seule série : `ONLY_SERIES=austa Rscript code/01_analyse.R`.

Le PDF est produit en imprimant une page HTML avec Google Chrome (ou Chromium, ou Edge), qui doit être installé sur la machine.

Pour produire seulement l'HTML : `HTML_ONLY=1 Rscript code/05_rapport.R` (PowerShell : `$env:HTML_ONLY='1'`). Le fichier est `resultats/rapport.html` et utilise les figures via des chemins relatifs. Pour régénérer uniquement certains graphiques : `ONLY_FIGURES=05,08 Rscript code/02_figures.R`.

Le script `04_verifications.R` contrôle les six séries : identité des données, RMSE/MAE/MAPE/MASE recalculées, RMSE de VC, choix selon les rangs, Ljung-Box final et valeurs des prévisions/intervalles. Il s'arrête explicitement si une série ou son fichier manque, ou si un horizon imposé est incorrect. Les versions utilisées sont enregistrées dans `resultats/verifications.txt`. Ce script ne relance pas `01_analyse.R`.

Une seconde vérification indépendante a ré-estimé les modèles retenus aux 330 origines de VC et contrôlé 4 950 erreurs, ainsi que les prévisions finales, leurs intervalles, les classements et les statistiques de Ljung-Box. Tous ces contrôles passent ; l'écart numérique maximal entre les ré-estimations et les valeurs sauvegardées est de 1,08 × 10⁻¹⁰. La trace est dans `resultats/verification_independante.txt`. Cette vérification a aussi corrigé les étiquettes de retard saisonnier dans `04_verifications.R` ; les graphiques et les résultats du rapport étaient déjà corrects.

La revue approfondie confronte les interprétations au cours, au manuel FPP2 et à la documentation officielle. Elle précise le fonctionnement des méthodes STL, la correction de biais de Box-Cox et les années complètes dans les descriptions saisonnières. Trois exemples officiels (Google, h02, elecequip) ont été reproduits aux arrondis publiés. Le rapport contient désormais des références cliquables. Les calculs enregistrés, les prévisions et les choix de modèles restent inchangés ; voir `resultats/revue_approfondie.txt`.

Une ré-exécution complète de `01_analyse.R` a ensuite été faite dans un dossier séparé, sans réutiliser les objets calculés. Les 52 candidats et leurs 45 184 erreurs de VC ont été comparés au rendu ; les choix et les valeurs affichées sont reproduits. Quelques erreurs intermédiaires de VC ARIMA présentent de petits écarts numériques, au plus 0,000093 point d'indice pour elecequip, sans modifier les scores affichés ni les classements. Les 37 figures ont été régénérées et l'HTML reconstruit était identique à celui du rendu à cette étape. Le contrôle renforcé passe sur les deux jeux de résultats ; voir `resultats/reproductibilite.txt`. Le contrôle d'unité complémentaire, postérieur à cette reproduction, a corrigé les étiquettes monétaires et ajouté une note de source, sans changer les résultats numériques ; voir `resultats/discrepancies.txt`.
