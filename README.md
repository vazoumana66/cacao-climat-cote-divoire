# Cacao, prix et climat en Côte d'Ivoire

Étude économétrique de la production de cacao entre 1994 et 2024 : rôle du prix mondial, de la température et des pluies.

📄 [Rapport](rapport.pdf) · 💻 [Analyse](scripts/analyse.R)

## Résultats

**Une régression simple attribue au climat une hausse qui vient surtout de la tendance.**

<img src="figures/effet_temperature.png" width="85%" alt="Effet d'un degré de plus sur la production selon le modèle">

| Modèle | Effet d'un degré de plus | Intervalle à 95 % |
| --- | --- | --- |
| Niveaux | +65 % | +21 à +124 % |
| **Niveaux avec tendance** | **+19 %** | **+8 à +30 %** |
| Variations annuelles | +15 % | −2 à +35 % |

La tendance explique à elle seule 84 % des variations de la production. Les pluies n'ont pas d'effet mesurable.

<img src="figures/series.png" width="90%" alt="Production, prix mondial, température et précipitations de 1994 à 2024">

## Démarche

1. Constitution d'une base annuelle à partir de quatre sources
2. Tests de stationnarité et de cointégration
3. Comparaison de trois modèles, avec erreurs types de Newey-West
4. Contrôle de l'autocorrélation, de l'homoscédasticité et de la sensibilité aux données

## Recommandations

- Mesurer les surfaces et les rendements pour isoler l'effet du climat
- Travailler à l'échelle des régions et des saisons
- Protéger le revenu des producteurs face à la volatilité du prix mondial

## Utilisation

```r
install.packages(c("tidyverse", "tseries", "lmtest", "sandwich"))
source("scripts/analyse.R")
```

## Outils

R · tidyverse · tseries · lmtest · sandwich

## Auteurs

KANTE Vazoumana · OULOBO Elmas Trésor  
Master 1 Data Science & IA, Université Félix Houphouët-Boigny

Données : [détail des sources](data/README.md)
