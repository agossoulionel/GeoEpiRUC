# =============================================================================
# Génération du code R équivalent aux actions faites dans l'application
# Chaque fonction renvoie un bloc de code commenté, prêt à copier dans R.
# =============================================================================

# Écrit une valeur R sous forme de texte : "texte", 12, c("a", "b"), NULL
# Nom de colonne utilisable dans une formule R (entre accents graves si besoin)
code_nom <- function(x) if (identical(make.names(x), x)) x else paste0("`", x, "`")

code_val <- function(x) {
  if (is.null(x) || length(x) == 0) return("NULL")
  if (is.logical(x)) return(if (length(x) == 1) as.character(x) else paste0("c(", paste(x, collapse = ", "), ")"))
  if (is.numeric(x)) {
    f <- vapply(x, function(v) format(v, scientific = FALSE, trim = TRUE), character(1))
    return(if (length(x) == 1) f else paste0("c(", paste(f, collapse = ", "), ")"))
  }
  x <- as.character(x)
  q <- paste0('"', gsub('"', '\\\\"', gsub("\\\\", "/", x)), '"')
  if (length(q) == 1) q else paste0("c(", paste(q, collapse = ", "), ")")
}

# Une période lue dans l'interface est du texte : la remettre en nombre si possible
code_periode <- function(p) {
  if (is.null(p)) return("NULL")
  n <- suppressWarnings(as.numeric(p))
  if (!is.na(n)) code_val(n) else code_val(p)
}

code_entete <- function() {
  paste0(
    "# =============================================================\n",
    "# Analyse g\u00e9o-\u00e9pid\u00e9miologique avec GeoEpiRUC\n",
    "# Code g\u00e9n\u00e9r\u00e9 par l'application le ", format(Sys.time(), "%d/%m/%Y \u00e0 %H:%M"), "\n",
    "# Ex\u00e9cutez les blocs dans l'ordre (Ctrl + Entr\u00e9e).\n",
    "# =============================================================\n\n",
    "library(GeoEpiRUC)\n",
    "library(ggplot2)\n")
}

code_carte <- function(source, fichiers = NULL, pays = NULL, niveau = NULL) {
  if (is.null(source)) return(NULL)
  switch(source,
    exemple = paste0(
      "# --- \u00c9tape 1 : la carte (jeu d'exemple : Caroline du Nord) ---\n",
      "carte <- ge_lire_carte(system.file(\"shape/nc.shp\", package = \"sf\"))\n"),
    gadm = if (!is.null(pays)) paste0(
      "# --- \u00c9tape 1 : la carte (limites GADM 4.1) ---\n",
      "# Pays ", pays, ", niveau administratif ", niveau, " (internet n\u00e9cessaire la premi\u00e8re fois)\n",
      "carte <- ge_gadm(", code_val(pays), ", niveau = ", niveau, ")\n",
      "plot(sf::st_geometry(carte))\n"),
    fichier = if (!is.null(fichiers)) {
      principal <- fichiers[grepl("\\.(shp|zip|geojson|json|gpkg|kml)$", tolower(fichiers))][1]
      if (is.na(principal)) principal <- fichiers[1]
      paste0(
        "# --- \u00c9tape 1 : la carte (fichier import\u00e9) ---\n",
        "# Remplacez le chemin par l'emplacement du fichier sur votre ordinateur.\n",
        if (grepl("\\.shp$", tolower(principal))) "# Les fichiers .shx, .dbf et .prj doivent \u00eatre dans le m\u00eame dossier.\n" else "",
        "carte <- ge_lire_carte(", code_val(principal), ")\n",
        "plot(sf::st_geometry(carte))\n")
    })
}

code_donnees <- function(source, fichier = NULL) {
  if (identical(source, "tableau") && !is.null(fichier)) {
    paste0(
      "# --- \u00c9tape 2 : les donn\u00e9es ---\n",
      "# Remplacez le chemin par l'emplacement du fichier sur votre ordinateur.\n",
      "donnees <- ge_lire_donnees(", code_val(fichier), ")\n",
      "head(donnees)\n",
      "str(donnees)\n")
  } else if (identical(source, "carte")) {
    "# --- \u00c9tape 2 : les donn\u00e9es sont d\u00e9j\u00e0 dans la carte ---\ndonnees <- NULL\n"
  }
}

code_jointure <- function(cfg, periode, multiplicateur, source_donnees) {
  if (is.null(cfg)) return(NULL)
  arg <- c(
    "  carte            = carte",
    "  donnees          = donnees",
    paste0("  id_carte         = ", code_val(cfg$id_carte)),
    if (identical(source_donnees, "tableau")) paste0("  id_donnees       = ", code_val(cfg$id_don)),
    paste0("  nom_carte        = ", code_val(cfg$nom)),
    if (!is.null(cfg$temps)) paste0("  temps            = ", code_val(cfg$temps)),
    if (!is.null(cfg$temps)) paste0("  periode          = ", code_periode(periode)),
    if (!is.null(cfg$cas)) paste0("  cas              = ", code_val(cfg$cas)),
    if (!is.null(cfg$pop)) paste0("  population       = ", code_val(cfg$pop)),
    if (length(cfg$autres)) paste0("  autres           = ", code_val(cfg$autres)),
    if (!is.null(cfg$strates)) paste0("  strates          = ", code_val(cfg$strates)),
    paste0("  multiplicateur   = ", code_val(multiplicateur)),
    if (isTRUE(cfg$par_nom)) "  jointure_par_nom = TRUE")
  paste0(
    "# --- \u00c9tape 3 : joindre les donn\u00e9es \u00e0 la carte et calculer les indicateurs ---\n",
    if (!is.null(cfg$temps)) paste0("# periode = NULL cumule toutes les p\u00e9riodes ; ici : ",
                                    if (is.null(periode)) "toutes" else periode, "\n") else "",
    if (!is.null(cfg$strates)) "# Les cas attendus sont standardis\u00e9s sur les strates (standardisation indirecte).\n" else "",
    "base <- ge_joindre(\n", paste(arg, collapse = ",\n"), "\n)\n\n",
    "# Contr\u00f4le de la jointure : les deux premi\u00e8res lignes doivent \u00eatre vides\n",
    "attr(base, \"non_apparies\")   # identifiants du tableau absents de la carte\n",
    "attr(base, \"sans_donnees\")   # zones de la carte sans donn\u00e9es\n",
    "attr(base, \"standardisation\")\n\n",
    "# Tableau des r\u00e9sultats (taux, SIR, RR liss\u00e9...)\n",
    "resultats <- sf::st_drop_geometry(base)\n",
    "head(resultats)\n")
}

code_evolution <- function(cfg, var, multiplicateur) {
  if (is.null(cfg) || is.null(cfg$temps) || is.null(var) || !nzchar(var)) return(NULL)
  t <- code_val(cfg$temps)
  agg <- if (var == "taux") paste0(
      "evol <- aggregate(cbind(", code_nom(cfg$cas), ", ", code_nom(cfg$pop), ") ~ ", code_nom(cfg$temps), ", data = donnees, FUN = sum)\n",
      "evol$valeur <- evol[[", code_val(cfg$cas), "]] / evol[[", code_val(cfg$pop), "]] * ", code_val(multiplicateur), "\n")
    else {
      col <- if (var == "cas") cfg$cas else if (var == "population") cfg$pop else var
      fun <- if (var %in% c("cas", "population")) "sum" else "mean"
      paste0("evol <- aggregate(", code_nom(col), " ~ ", code_nom(cfg$temps), ", data = donnees, FUN = ", fun, ")\n",
             "names(evol)[2] <- \"valeur\"\n")
    }
  paste0(
    "# --- \u00c9volution dans le temps (ensemble des zones) : ", var, " ---\n",
    agg,
    "ggplot(evol, aes(.data[[", t, "]], valeur)) +\n",
    "  geom_line(linewidth = 1, colour = \"#1B2A4A\") + geom_point(size = 2) +\n",
    "  labs(x = \"P\u00e9riode\", y = ", code_val(var), ") + theme_minimal(base_size = 12)\n")
}

code_carte_choro <- function(var, methode, n, palette, fond, titre, source, noms, periode) {
  if (is.null(var) || !nzchar(var)) return(NULL)
  paste0(
    "# --- Cartes : ", var, " ---\n",
    "# Carte interactive (panneau Viewer)\n",
    "ge_carte(base, ", code_val(var), ", methode = ", code_val(methode), ", n = ", n,
    ", palette = ", code_val(palette), ", fond = ", code_val(fond), ")\n\n",
    "# Carte statique pour un rapport, enregistr\u00e9e en PNG\n",
    "carte_png <- ge_carte_statique(base, ", code_val(var), ", methode = ", code_val(methode), ", n = ", n,
    ", palette = ", code_val(palette), ",\n",
    "                               titre = ", code_val(if (nzchar(titre)) titre else var),
    ", sous_titre = ", code_val(paste("P\u00e9riode :", periode)),
    ",\n                               source = ", code_val(source), ", etiquettes = ", code_val(isTRUE(noms)), ")\n",
    "carte_png\n",
    "ggsave(", code_val(paste0("carte_", var, ".png")), ", carte_png, width = 10, height = 8, dpi = 300, bg = \"white\")\n")
}

code_autocorrelation <- function(p) {
  if (is.null(p)) return(NULL)
  vois <- paste0("voisins <- ge_voisinage(base, type = ", code_val(p$vois),
                 if (p$vois == "knn") paste0(", k = ", p$k) else "",
                 if (p$vois == "distance") paste0(", distance_km = ", p$dist) else "", ")\n")
  paste0(
    "# --- Autocorr\u00e9lation spatiale : ", p$var, " ---\n",
    "# Matrice de voisinage\n", vois,
    "voisins   # nombre moyen de voisins et zones isol\u00e9es\n\n",
    "# Indice de Moran global\n",
    "moran <- ge_moran(base[[", code_val(p$var), "]], voisins, nsim = ", p$nsim, ", alpha = ", p$alpha, ")\n",
    "moran\n\n",
    "# Agr\u00e9gats locaux (LISA)\n",
    "lisa <- ge_lisa(base[[", code_val(p$var), "]], voisins, alpha = ", p$alpha,
    ", permutations = ", code_val(isTRUE(p$perm)), ", nsim = ", p$nsim, ", ajustement = ", code_val(p$ajust), ")\n",
    "table(lisa$type)\n",
    "ge_diagramme_moran(lisa, moran$I)\n",
    "ge_carte_classes(base, lisa$type, ge_couleurs_lisa, titre = \"Agr\u00e9gats LISA\")\n\n",
    "# Points chauds et points froids (Getis-Ord Gi*)\n",
    "gi <- ge_getis(base[[", code_val(p$var), "]], voisins, alpha = ", p$alpha, ", ajustement = ", code_val(p$ajust), ")\n",
    "table(gi$classe)\n",
    "ge_carte_classes(base, gi$classe, ge_couleurs_gi, titre = \"Getis-Ord Gi*\")\n\n",
    "# Cartes statiques pour un rapport\n",
    "ggsave(\"carte_lisa.png\", ge_carte_statique(base, classes = lisa$type, couleurs = ge_couleurs_lisa,\n",
    "       titre = \"Agr\u00e9gats spatiaux (LISA)\"), width = 10, height = 8, dpi = 300, bg = \"white\")\n",
    "ggsave(\"carte_getis_ord.png\", ge_carte_statique(base, classes = gi$classe, couleurs = ge_couleurs_gi,\n",
    "       titre = \"Points chauds et points froids (Gi*)\"), width = 10, height = 8, dpi = 300, bg = \"white\")\n")
}

code_kulldorff <- function(p) {
  if (is.null(p)) return(NULL)
  paste0(
    "# --- Balayage spatial de Kulldorff (mod\u00e8le de Poisson) ---\n",
    "scan <- ge_scan_kulldorff(base, cas = \"cas\", attendus = \"attendus\",\n",
    "                          part_max = ", p$part, ", nsim = ", p$nsim, ")\n",
    "scan$agregats          # centre, rayon (km), observ\u00e9s, attendus, RR, p\n",
    "base$agregat <- scan$zone_agregat\n")
}

code_bayes <- function(p) {
  if (is.null(p)) return(NULL)
  if (p$modele == "eb") {
    paste0(
      "# --- Lissage bay\u00e9sien empirique (Poisson-Gamma) ---\n",
      "eb <- ge_bayes_empirique(base$cas, base$attendus, seuil = ", p$seuil, ")\n",
      "base$rr_modele   <- eb$rr\n",
      "base$prob_modele <- eb$prob_depasse\n",
      "ge_carte(base, \"rr_modele\", methode = \"rr\", palette = \"RdYlBu (invers\u00e9e)\")\n",
      "ge_carte(base, \"prob_modele\", methode = \"prob\", palette = \"YlOrRd\")\n",
      "sum(base$prob_modele > 0.95, na.rm = TRUE)   # zones \u00e0 risque quasi certain\n")
  } else {
    paste0(
      "# --- Mod\u00e8le hi\u00e9rarchique spatial BYM2 (INLA) ---\n",
      "ge_inla_disponible()   # doit renvoyer TRUE\n",
      "voisins_bym2 <- ge_voisinage(base, \"queen\")\n",
      "bym2 <- ge_bym2(base, voisins_bym2, cas = \"cas\", attendus = \"attendus\",\n",
      "                covariables = ", code_val(p$cov), ", seuil = ", p$seuil, ")\n",
      "bym2$effets_fixes      # risques relatifs des covariables\n",
      "bym2$hyperparametres   # phi : part de la variance d'origine spatiale\n",
      "c(DIC = bym2$dic, WAIC = bym2$waic)\n",
      "base$rr_modele   <- bym2$rr\n",
      "base$prob_modele <- bym2$prob_depasse\n",
      "ge_carte(base, \"rr_modele\", methode = \"rr\", palette = \"RdYlBu (invers\u00e9e)\")\n",
      "ge_carte(base, \"prob_modele\", methode = \"prob\", palette = \"YlOrRd\")\n",
      "ggsave(\"carte_probabilite.png\", ge_carte_statique(base, \"prob_modele\", methode = \"prob\", palette = \"YlOrRd\",\n",
      "       titre = \"Probabilit\u00e9 que le risque relatif d\u00e9passe ", p$seuil, "\"), width = 10, height = 8, dpi = 300, bg = \"white\")\n")
  }
}

code_points <- function(fichier, lon, lat, h, compte, id_carte) {
  if (is.null(fichier)) return(NULL)
  paste0(
    "# --- Donn\u00e9es ponctuelles (GPS) et densit\u00e9 ---\n",
    "# Remplacez le chemin par l'emplacement du fichier sur votre ordinateur.\n",
    "gps <- ge_lire_donnees(", code_val(fichier), ")\n",
    "points <- ge_points(gps, lon = ", code_val(lon), ", lat = ", code_val(lat), ")\n",
    "densite <- ge_densite(points, facteur = ", h, ")\n",
    "attr(densite, \"bande_km\")   # largeur du noyau en km\n",
    "terra::plot(densite, main = \"Densit\u00e9 (points par km\u00b2)\")\n",
    if (isTRUE(compte)) paste0(
      "\n# Nombre de points par zone, ajout\u00e9 \u00e0 la base\n",
      "comptes <- ge_compter_points(points, carte, id = ", code_val(id_carte), ")\n",
      "base$n_points <- comptes$n_points[match(base$id, as.character(comptes$id))]\n") else "")
}

code_export <- function(actif) {
  if (!isTRUE(actif)) return(NULL)
  paste0(
    "# --- Exporter les r\u00e9sultats ---\n",
    "write.csv2(sf::st_drop_geometry(base), \"resultats.csv\", row.names = FALSE)\n",
    "ge_exporter(base, \"couche_resultats.gpkg\")   # \u00e0 ouvrir dans QGIS ou ArcGIS\n")
}
