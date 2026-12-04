# Scripts de validation

- `validation.R` : compare les résultats de GeoEpiRUC à des implémentations de référence (spdep, stats, formules exactes) et évalue Kulldorff par simulation.
- `robustesse.R` : 23 situations difficiles (formats, encodages, identifiants, îles, valeurs manquantes).
- `validation_windows.R` : compare le modèle BYM2 à un appel direct à INLA (INLA requis).

Lancement : `source(system.file("validation", "validation.R", package = "GeoEpiRUC"))`.
