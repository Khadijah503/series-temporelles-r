# Séries temporelles en R : prévoir six séries

Travaux pratiques du cours de séries temporelles du Master 2 Machine Learning pour la Science des Données (Université Paris Cité), par Khadidiatou Diome et Wael Akil.

Pour six séries du package `fpp2`, il fallait trouver le modèle qui donne la meilleure prévision sur un horizon imposé : lissage exponentiel (Holt, Holt-Winters, ETS), décomposition STL, ARIMA et méthodes de référence, départagés par validation croisée temporelle.

| Série | h | Modèle retenu | RMSE sur le test |
|---|---|---|---|
| wmurders | 5 | Holt amorti | 0,219 |
| austa | 8 | Drift | 0,320 |
| qcement | 8 | Holt-Winters multiplicatif, ETS(M,A,M) | 0,101 |
| elecequip | 24 | STL + ETS(A,Ad,N) | 6,58 |
| debitcards | 24 | Holt-Winters multiplicatif, ETS(M,A,M) | 1,085 |
| goog200 | 20 | Drift | 11,34 |

<p align="center">
  <img src="TP2/figures/elecequip_07_prevision.png" width="48%" alt="Prévision de elecequip">
  <img src="TP2/figures/debitcards_03_stl.png" width="48%" alt="Décomposition STL de debitcards">
</p>

Le détail (organisation du code, choix des modèles, vérifications) est dans [`TP2/README.md`](TP2/README.md), et le rapport dans [`TP2/rapport/`](TP2/rapport/).

**Stack** : R, `forecast`, `fpp2`, `ggplot2`, rapport généré en R.

## Aperçu

![Prévision finale de la production d’équipements électriques, avec ses intervalles.](docs/captures/elecequip_07_prevision.jpg)
*Prévision finale de la production d’équipements électriques, avec ses intervalles.*

![Décomposition STL : tendance, saisonnalité et reste.](docs/captures/elecequip_03_stl.jpg)
*Décomposition STL : tendance, saisonnalité et reste.*

![Validation croisée temporelle : erreur des modèles selon la date d’origine.](docs/captures/elecequip_08_cv.jpg)
*Validation croisée temporelle : erreur des modèles selon la date d’origine.*

![Saisonnalité des paiements par carte, une courbe par année.](docs/captures/debitcards_02_saison.jpg)
*Saisonnalité des paiements par carte, une courbe par année.*

![Contrôle des résidus du modèle retenu : autocorrélation et distribution.](docs/captures/austa_06_residus.jpg)
*Contrôle des résidus du modèle retenu : autocorrélation et distribution.*

Plus de détails sur le [portfolio](https://khadijah503.github.io/#/projet/seriestemp).

