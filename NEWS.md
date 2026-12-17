# GeoEpiRUC 1.1.1

* Nouvel onglet **Code R** dans l'application : chaque action (import de la
  carte et des données, jointure, cartes, évolution, autocorrélation,
  Kulldorff, modèles bayésiens, points GPS, exports) produit le code R
  équivalent, commenté, à copier ou à télécharger en script `.R`.
* Bouton **Code R de cette étape** dans chaque onglet.
* Les packages de l'application (shiny, bslib, DT, plotly, markdown) et
  geodata sont maintenant installés avec GeoEpiRUC : la liste de tous les
  pays GADM est disponible dès l'installation.
* Message clair si geodata manque, au lieu d'une liste réduite au Bénin.

# GeoEpiRUC 1.1.0

* Standardisation indirecte par strates (âge, sexe) dans `ge_joindre()`.
* Intervalles de confiance exacts (Poisson) des taux et des SIR.
* Nouvelle fonction `ge_scan_kulldorff()` : balayage spatial de Kulldorff.
* Correction des tests multiples (FDR, Bonferroni, Holm) pour LISA et Gi*.
* Zones sans valeur exclues des calculs d'autocorrélation (voisinage restreint).
* Jointure robuste : zéros initiaux, noms de lieux (`jointure_par_nom`), identifiants en double.
* Densité exprimée en points par km² dans une projection équidistante.
* Lecture des CSV encodés en Windows (latin1) et des fichiers tabulés.
* Cartes de publication avec échelle graphique et légendes lisibles.
* Vignette « Prise en main ».

# GeoEpiRUC 1.0.0

* Première version : import, jointure, indicateurs, cartes, Moran, LISA, Gi*,
  Bayes empirique, BYM2 (INLA), densité de points et application Shiny.
