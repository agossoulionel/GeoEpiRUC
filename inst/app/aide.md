## GeoEpi RUC : guide des méthodes

GeoEpi RUC est une solution d'analyse spatiale et de cartographie qui fonctionne sans écrire de code. Elle convient à tout domaine où les données sont rattachées à des zones géographiques (communes, districts sanitaires, régions, quartiers) ou à des points GPS : santé publique, surveillance épidémiologique, nutrition, éducation, agriculture, environnement, économie.

Toutes les analyses de l'application existent aussi sous forme de fonctions R du package `GeoEpiRUC` (préfixe `ge_`), pour les utilisateurs qui préfèrent travailler dans un script.

### 1. Préparer les données

**La carte** peut venir de trois sources :

- un fichier importé : shapefile (fichiers .shp, .shx, .dbf et .prj sélectionnés ensemble ou rassemblés dans un .zip), GeoJSON, GeoPackage ou KML ;
- les limites administratives de n'importe quel pays, téléchargées depuis la base GADM 4.1 (niveau 0 à 3) ;
- un jeu d'exemple pour s'exercer.

**Les données** peuvent être déjà dans la carte (table attributaire) ou dans un tableau séparé (CSV, Excel, SPSS, Stata) avec une ligne par zone, ou une ligne par zone et par période. Le bouton *Télécharger un modèle de saisie* fournit un tableau prêt à remplir avec les identifiants exacts des zones.

**Les colonnes** : identifiant commun à la carte et au tableau, nom des zones, période (facultative), strates d'âge ou de sexe (facultatives), nombre de cas et population (facultatifs), et tout autre indicateur numérique. Lorsque plusieurs lignes existent pour une zone, les cas et la population sont additionnés et les autres indicateurs sont moyennés.

La jointure tolère les zéros initiaux ("001" et "1" sont reconnus comme identiques). L'option *Joindre par nom de lieu* ignore en plus les majuscules, les accents, les espaces et les tirets ("Kalalé" et "KALALE").

L'onglet *Contrôle de la jointure* signale les zones sans données et les identifiants qui ne correspondent à aucune zone.

### 2. Indicateurs calculés (si cas et population sont fournis)

- **Taux brut** : cas / population, pour 100, 1 000, 10 000 ou 100 000 habitants. Sur plusieurs périodes cumulées, la population est additionnée (personnes-temps).
- **Cas attendus (E)** : population de la zone multipliée par le taux global (standardisation indirecte). Si une colonne de strates est indiquée (groupes d'âge, sexe), E est la somme, sur les strates, de la population de la strate multipliée par le taux spécifique de cette strate dans l'ensemble de la zone d'étude.
- **Ratio standardisé d'incidence (SIR = O / E)** : 1,30 signifie 30 % de cas en plus que l'attendu. Le SIR est instable dans les petites populations, d'où l'intérêt du lissage.
- **Intervalles de confiance à 95 %** du taux et du SIR : méthode exacte fondée sur la loi de Poisson (Garwood), identique à `poisson.test()` de R.

### 3. Cartographie

Discrétisation par quantiles, seuils naturels de Jenks, intervalles égaux, valeurs arrondies ou écart-type. Pour le SIR et les risques relatifs, les classes sont centrées sur 1 avec une palette divergente ; pour les probabilités, les seuils sont 0,2, 0,5, 0,8 et 0,95. Chaque carte s'exporte en image haute résolution (300 dpi) avec titre, source et flèche du nord, et l'ensemble des résultats s'exporte en couche SIG (GeoPackage) lisible dans QGIS ou ArcGIS.

### 4. Autocorrélation spatiale

- **Voisinage** : contiguïté reine ou tour, k plus proches voisins, ou distance seuil en kilomètres. Poids standardisés en ligne.
- **Indice de Moran global** : I > 0 indique un regroupement des valeurs semblables, I < 0 une dispersion. Test par approximation normale et par permutations de Monte Carlo.
- **LISA (Anselin, 1995)** : agrégats *Haut-Haut* (zones à valeur élevée entourées de valeurs élevées), *Bas-Bas*, et zones atypiques *Haut-Bas* ou *Bas-Haut*. L'option par permutations donne des p-values plus robustes.
- **Getis-Ord Gi\*** : points chauds et points froids.

Avec de nombreux tests locaux, quelques zones peuvent être significatives par hasard. L'option *Correction des tests multiples* (FDR de Benjamini-Hochberg, Bonferroni ou Holm) limite ce risque. Les zones sans valeur sont exclues et le voisinage est restreint aux zones renseignées.

- **Balayage spatial de Kulldorff (1997)** : des fenêtres circulaires centrées sur chaque zone grandissent jusqu'à contenir une part maximale des cas attendus (50 % par défaut). La fenêtre dont le rapport de vraisemblance (modèle de Poisson) est le plus élevé est l'agrégat le plus probable ; sa p-value est obtenue par simulations de Monte Carlo. Des agrégats secondaires ne chevauchant pas les précédents sont aussi rapportés. C'est la méthode du logiciel SaTScan.

### 5. Modélisation bayésienne

- **Bayes empirique Poisson-Gamma (Clayton et Kaldor, 1987)** : rapproche les SIR extrêmes des petites zones de la moyenne générale.
- **Modèle BYM2 (Riebler et al., 2016), ajusté avec INLA** : combine un effet spatial structuré (les voisins se ressemblent) et un effet non structuré. On peut ajouter des **covariables** de zone ; leurs effets sont donnés en risques relatifs pour une augmentation d'un écart-type.
- **Probabilité de dépassement** : probabilité a posteriori que le risque relatif dépasse un seuil choisi. Une zone avec P > 0,95 est à risque élevé avec une forte certitude : c'est la carte la plus utile pour cibler les interventions.

### 6. Points et densité

À partir de coordonnées GPS en degrés décimaux, l'application affiche les points et estime une surface d'intensité par noyau gaussien, exprimée en **points par km²** (calcul dans une projection équidistante centrée sur les données ; largeur de bande par la règle de Scott, modulable). Elle peut aussi compter les points par zone. Ce comptage devient une variable (`n_points`) utilisable dans les cartes et l'autocorrélation.

### 7. Utiliser les fonctions dans un script R

```r
library(GeoEpiRUC)
carte   <- ge_gadm("BEN", niveau = 2)              # ou ge_lire_carte("communes.shp")
donnees <- ge_lire_donnees("mes_donnees.xlsx")
base    <- ge_joindre(carte, donnees, id_carte = "id", id_donnees = "code",
                      nom_carte = "nom", cas = "cas", population = "population")
ge_carte(base, "sir", methode = "rr", palette = "RdYlBu (inversée)")
v <- ge_voisinage(base, "queen")
ge_moran(base$taux, v)
base$lisa <- ge_lisa(base$taux, v)$type
modele <- ge_bym2(base, v)                         # nécessite INLA
lancer_geoepi()                                    # ouvre l'application
```

### 8. Références

- Anselin L. (1995). Local indicators of spatial association: LISA. *Geographical Analysis*, 27(2), 93-115.
- Clayton D., Kaldor J. (1987). Empirical Bayes estimates of age-standardized relative risks for use in disease mapping. *Biometrics*, 43, 671-681.
- Kulldorff M. (1997). A spatial scan statistic. *Communications in Statistics, Theory and Methods*, 26(6), 1481-1496.
- Getis A., Ord J. K. (1992). The analysis of spatial association by use of distance statistics. *Geographical Analysis*, 24(3), 189-206.
- Moraga P. (2019). *Geospatial Health Data: Modeling and Visualization with R-INLA and Shiny*. Chapman & Hall/CRC.
- Riebler A., Sørbye S. H., Simpson D., Rue H. (2016). An intuitive Bayesian spatial model for disease mapping that accounts for scaling. *Statistical Methods in Medical Research*, 25(4), 1145-1165.

---
*GeoEpi RUC, version 1.1. R Users Community. Limites administratives : GADM 4.1 (usage libre à des fins non commerciales, voir gadm.org).*
