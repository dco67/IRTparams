# Paramètres IRT

**Visualiser la difficulté, la discrimination et les courbes des items d'un test.**

Cette application Shiny, entièrement en français, fait partie de [DCStats](https://dcstats.org), un ensemble gratuit d'applications et de manuels pour apprendre les statistiques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/IRTparams/)
- [Consulter le manuel pédagogique](https://dcstats.org/simIRT/chapters/02-modeles-dichotomiques.html)

## Dans l'application

- Visualisation des modèles
- Comprendre les modèles IRT
- Expérimentation IRT
- Vue d'ensemble
- Précision des estimations
- Information du test
- Analyse par niveau
- Distribution des θ

## Exécuter l'application localement

Installez R, puis les paquets nécessaires :

```r
install.packages(c("shiny", "knitr", "tidyverse", "bslib", "plotly", "latex2exp", "dplyr", "shinyjs", "tippy"))
```

Depuis le dossier du dépôt :

```r
shiny::runApp()
```

## Licence

Code de l'application : GPL-3.0. Voir le fichier `LICENSE`.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
