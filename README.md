# World Happiness Score (2015–2019)

Projet de BUT Science des données de Vince Mollet Plumel et Amine Ettaqui. Tableau de bord R Shiny pour explorer les scores de bonheur de 164 pays : carte, filtres, distribution et comparaisons. Les corrélations ne démontrent pas un lien causal.

Données : [World Happiness Report sur Kaggle (SDSN)](https://www.kaggle.com/datasets/unsdsn/world-happiness), CC0. Les cinq fichiers annuels ont été harmonisés et réunis dans `bonheur_2015_2019.csv`.

## Lancer en local

```r
install.packages(c("shiny", "dplyr", "readr", "plotly", "tibble"))
shiny::runApp()
```

Lancer depuis le dossier contenant `app.R` et le CSV.
