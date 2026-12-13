# TP 2 Séries temporelles : prévision de six séries

Khadidiatou DIOME et Wael AKIL

Le but du TP est de trouver, pour six séries du package R `fpp2`, le modèle qui donne la meilleure prévision sur un horizon h imposé. Le rendu est le rapport PDF dans [`rapport/`](rapport/Rapport_TP2_Forecasting.pdf). Le code R qui produit tous les calculs, les graphiques et le rapport est dans [`code/`](code/).

## Séries et modèles retenus

| Série | Contenu | h | Modèle retenu | RMSE sur le test |
|---|---|---|---|---|
| wmurders | Taux annuel de meurtres de femmes aux États-Unis | 5 | Holt amorti | 0,219 |
| austa | Visiteurs internationaux en Australie (millions, annuel) | 8 | Drift | 0,320 |
| qcement | Production trimestrielle de ciment en Australie | 8 | Holt-Winters multiplicatif, ETS(M,A,M) | 0,101 |
| elecequip | Commandes d'équipements électriques, zone euro (mensuel) | 24 | STL + ETS(A,Ad,N) | 6,58 |
| debitcards | Paiements par carte de débit en Islande (mensuel) | 24 | Holt-Winters multiplicatif, ETS(M,A,M) | 1,085 |
| goog200 | Cours de clôture de l'action Google (200 séances) | 20 | Drift | 11,34 |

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
| 08 | erreur de validation croisée selon la date de départ (elecequip seulement) |

## Démarche

Pour chaque série, on suit les mêmes étapes :

1. **Exploration** : tendance, saisonnalité, variance (graphique de la série, graphique saisonnier, STL).
2. **Transformation et stationnarité** : Box-Cox si la variance augmente avec le niveau (λ choisi par la méthode de Guerrero), différenciations simple et saisonnière, test KPSS.
3. **ACF et PACF** sur la série stationnaire pour orienter vers un AR, un MA ou un ARMA, comparé au modèle choisi par `auto.arima`.
4. **Comparaison des modèles** : méthodes simples (moyenne, naïf, naïf saisonnier, drift), lissages exponentiels (SES, Holt, Holt amorti, Holt-Winters additif et multiplicatif, ETS), ARIMA/SARIMA et STL. Les h dernières valeurs servent de test. On compare la RMSE sur le test et la RMSE en validation croisée (`tsCV`), et on retient le modèle qui a la plus petite somme des deux rangs.
5. **Validation** : le modèle retenu est ré-estimé sur toute la série, puis on contrôle ses résidus (ACF, Ljung-Box, Shapiro-Wilk).
6. **Prévision** à l'horizon h avec intervalles à 80 % et 95 %.

## Relancer les calculs

Il faut R (version 4.3 ou plus récente) et les packages suivants :

```r
install.packages(c("fpp2", "urca", "ragg"))
```

Les scripts se lancent dans l'ordre, depuis la racine du dossier ou depuis `code/` :

```bash
Rscript code/01_analyse.R       # une dizaine de minutes (validation croisée)
Rscript code/02_figures.R       # environ une minute
Rscript code/05_rapport.R       # crée rapport/Rapport_TP2_Forecasting.pdf
Rscript code/04_verifications.R # facultatif, affiche les chiffres cités dans le texte
```

Les résultats sont déjà enregistrés dans `resultats/`. Pour modifier seulement le texte ou les graphiques, il n'est donc pas nécessaire de relancer `01_analyse.R`. Pour refaire une seule série : `ONLY_SERIES=austa Rscript code/01_analyse.R`.

Le PDF est produit en imprimant une page HTML avec Google Chrome (ou Chromium, ou Edge), qui doit être installé sur la machine.
