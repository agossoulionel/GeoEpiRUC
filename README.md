# GeoEpiRUC <img src="https://img.shields.io/badge/version-1.1.0-1B2A4A" alt="version"/> <img src="https://img.shields.io/badge/R-%E2%89%A5%204.1-C9A227" alt="R"/>

**Analyse spatiale et cartographie sanitaire, avec ou sans code.**

GeoEpiRUC est un package R de la **R Users Community**. Il réunit, dans des fonctions simples et dans une application Shiny entièrement en français, toutes les étapes d'une analyse spatiale de données par zone (communes, districts sanitaires, régions) ou par point GPS. Il s'adresse aux épidémiologistes, biostatisticiens, gestionnaires de programmes de santé, étudiants et à toute personne qui veut produire des cartes et des analyses spatiales rigoureuses.

## Fonctionnalités

| Étape | Fonctions | Méthodes |
|---|---|---|
| Import | `ge_lire_carte()`, `ge_lire_donnees()`, `ge_gadm()` | Shapefile, .zip, GeoJSON, GeoPackage, KML ; CSV, Excel, SPSS, Stata ; limites GADM 4.1 de tous les pays |
| Préparation | `ge_joindre()`, `ge_modele_saisie()`, `ge_normaliser_id()` | Jointure contrôlée (identifiants ou noms de lieux), agrégation par période |
| Indicateurs | `ge_indicateurs()` | Taux, cas attendus, SIR, intervalles de confiance exacts, standardisation indirecte par âge ou sexe |
| Cartographie | `ge_carte()`, `ge_carte_statique()` | Cartes interactives et cartes de publication (300 dpi, légende, échelle, nord) |
| Autocorrélation | `ge_voisinage()`, `ge_moran()`, `ge_lisa()`, `ge_getis()` | Moran global, LISA, Getis-Ord Gi*, corrections FDR, Bonferroni, Holm |
| Agrégats | `ge_scan_kulldorff()` | Balayage spatial de Kulldorff (modèle de Poisson, Monte Carlo) |
| Modélisation | `ge_bayes_empirique()`, `ge_bym2()` | Bayes empirique Poisson-Gamma, modèle BYM2 avec INLA et covariables, probabilités de dépassement |
| Points | `ge_points()`, `ge_densite()`, `ge_compter_points()` | Intensité par noyau (points par km²), comptage par zone |
| Export | `ge_exporter()` | GeoPackage, shapefile, GeoJSON |

## Installation

Méthode recommandée, depuis R-universe (versions déjà compilées, sans Rtools) :

```r
install.packages("GeoEpiRUC",
  repos = c("https://agossoulionel.r-universe.dev",
            "https://cloud.r-project.org"))
```

Autre méthode, depuis GitHub (Rtools nécessaire sous Windows) :

```r
install.packages("remotes")
remotes::install_github("agossoulionel/GeoEpiRUC", dependencies = TRUE, build_vignettes = TRUE)
```

Facultatif, INLA pour le modèle bayésien BYM2 :

```r
install.packages("INLA", repos = c(getOption("repos"),
                 INLA = "https://inla.r-inla-download.org/R/stable"), type = "binary")
```

## Utilisation sans code

```r
GeoEpiRUC::lancer_geoepi()
```

L'application s'ouvre dans le navigateur : préparation des données en trois étapes, évolution dans le temps, cartes, autocorrélation et balayage de Kulldorff, modélisation bayésienne, points et densité, guide des méthodes.

L'onglet **Code R** affiche, au fur et à mesure, le code R commenté qui refait exactement l'analyse faite à la souris : on le copie ou on le télécharge en script `.R`. Chaque onglet a aussi un bouton **Code R de cette étape**.

## Utilisation dans un script

```r
library(GeoEpiRUC)

carte   <- ge_gadm("BEN", niveau = 2)                 # ou ge_lire_carte("zones.shp")
donnees <- ge_lire_donnees("donnees.xlsx")

base <- ge_joindre(carte, donnees, id_carte = "nom", id_donnees = "commune",
                   nom_carte = "nom", temps = "annee", periode = 2025,
                   cas = "cas", population = "population", jointure_par_nom = TRUE)

ge_carte(base, "sir", methode = "rr", palette = "RdYlBu (inversée)")

v <- ge_voisinage(base, "queen")
ge_moran(base$taux, v)
base$lisa <- ge_lisa(base$taux, v, ajustement = "fdr")$type
ge_scan_kulldorff(base)

modele <- ge_bym2(base, v)                            # nécessite INLA
base$prob <- modele$prob_depasse

ggplot2::ggsave("carte_sir.png", ge_carte_statique(base, "sir", "rr",
                palette = "RdYlBu (inversée)", titre = "SIR par commune"),
                width = 10, height = 8, dpi = 300)
ge_exporter(base, "resultats.gpkg")
```

Le guide complet : `vignette("prise-en-main", package = "GeoEpiRUC")`.

## Validation

Les résultats de GeoEpiRUC ont été comparés à des implémentations de référence : indice de Moran (formule matricielle), Moran local et typologie LISA (`spdep::hotspot()`), Getis-Ord Gi* (formule de Getis et Ord), intervalles de confiance du SIR (`stats::poisson.test()`), Bayes empirique (`spdep::EBest()`), modèle BYM2 (appel direct à INLA). Les écarts sont nuls à la précision machine. Le balayage de Kulldorff a été évalué par simulation (taux de faux positifs et puissance). Le package contient 41 tests automatiques et passe `R CMD check`.

## Citer

> AGOSSOU M. L. (2026). *GeoEpiRUC : analyse spatiale et cartographie sanitaire sans code*. Package R version 1.1.0. R Users Community.

## Licence

GPL (>= 3). Les limites administratives GADM sont libres d'usage à des fins non commerciales (voir [gadm.org](https://gadm.org/license.html)).
