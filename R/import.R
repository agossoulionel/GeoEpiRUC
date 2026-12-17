#' Lire une carte (couche de polygones)
#'
#' Lit un shapefile, un fichier .zip contenant un shapefile, un GeoJSON, un
#' GeoPackage ou un KML. Les géométries sont validées et reprojetées en
#' coordonnées géographiques WGS84 (EPSG:4326).
#'
#' @param chemin Chemin du fichier. Pour un shapefile, indiquez le fichier
#'   `.shp` (les fichiers `.shx`, `.dbf` et `.prj` doivent être dans le même
#'   dossier) ou un vecteur de chemins incluant ces fichiers.
#' @param noms Noms d'origine des fichiers, utile quand les fichiers ont été
#'   envoyés par une application (noms temporaires). Facultatif.
#' @return Un objet `sf`.
#' @examples
#' carte <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
#' @export
ge_lire_carte <- function(chemin, noms = basename(chemin)) {
  if (length(chemin) > 1 || !identical(noms, basename(chemin))) {
    dossier <- tempfile("carte_")
    dir.create(dossier)
    cible <- file.path(dossier, noms)
    file.copy(chemin, cible, overwrite = TRUE)
    chemin <- cible
  }
  ext <- tolower(tools::file_ext(chemin))
  if (any(ext == "zip")) {
    dossier <- tempfile("zip_")
    utils::unzip(chemin[ext == "zip"][1], exdir = dossier)
    chemin <- list.files(dossier, recursive = TRUE, full.names = TRUE)
    ext <- tolower(tools::file_ext(chemin))
  }
  principal <- chemin[ext %in% c("shp", "geojson", "json", "gpkg", "kml")][1]
  if (is.na(principal)) {
    stop("Aucun fichier carte reconnu. Formats accept\u00E9s : shapefile (.shp avec .shx, .dbf, .prj), ",
         ".zip, .geojson, .gpkg ou .kml.", call. = FALSE)
  }
  if (tolower(tools::file_ext(principal)) == "shp") {
    racine <- tools::file_path_sans_ext(principal)
    if (!all(file.exists(paste0(racine, c(".shx", ".dbf"))))) {
      stop("Shapefile incomplet : les fichiers .shx et .dbf doivent accompagner le .shp.", call. = FALSE)
    }
  }
  ge_preparer_carte(sf::st_read(principal, quiet = TRUE))
}

#' Préparer une carte pour l'analyse
#'
#' Supprime les dimensions Z/M, valide les géométries et reprojette en WGS84.
#'
#' @param carte Objet `sf`.
#' @return Objet `sf` en EPSG:4326.
#' @export
ge_preparer_carte <- function(carte) {
  carte <- sf::st_zm(carte)
  if (is.na(sf::st_crs(carte))) sf::st_crs(carte) <- 4326
  carte <- sf::st_make_valid(carte)
  carte <- carte[!sf::st_is_empty(carte), ]
  sf::st_transform(carte, 4326)
}

#' Lire un tableau de données
#'
#' Lit un fichier CSV (séparateur virgule, point-virgule ou tabulation et
#' encodage UTF-8 ou Windows détectés automatiquement), Excel (.xlsx, .xls), SPSS (.sav) ou Stata (.dta).
#'
#' @param chemin Chemin du fichier.
#' @param nom Nom d'origine du fichier (sert à reconnaître le format).
#' @param feuille Feuille Excel à lire (1 par défaut).
#' @return Un `data.frame`.
#' @export
ge_lire_donnees <- function(chemin, nom = basename(chemin), feuille = 1) {
  ext <- tolower(tools::file_ext(nom))
  d <- switch(ext,
    xlsx = , xls = readxl::read_excel(chemin, sheet = feuille),
    sav = {
      .verifier_paquet("haven")
      haven::as_factor(haven::read_sav(chemin))
    },
    dta = {
      .verifier_paquet("haven")
      haven::as_factor(haven::read_dta(chemin))
    },
    {
      lignes <- readLines(chemin, n = 500, warn = FALSE)
      enc <- if (all(validUTF8(lignes))) "UTF-8" else "latin1"
      premiere <- iconv(lignes[1], from = enc, to = "UTF-8")
      n_pv <- lengths(regmatches(premiere, gregexpr(";", premiere)))
      n_v <- lengths(regmatches(premiere, gregexpr(",", premiere)))
      n_t <- lengths(regmatches(premiere, gregexpr("\t", premiere)))
      sep <- c(",", ";", "\t")[which.max(c(n_v, n_pv, n_t))]
      utils::read.csv(chemin, sep = sep, dec = if (sep == ";") "," else ".",
                      check.names = FALSE, fileEncoding = if (enc == "UTF-8") "UTF-8-BOM" else "latin1",
                      stringsAsFactors = FALSE)
    }
  )
  as.data.frame(d)
}

#' Télécharger les limites administratives d'un pays
#'
#' Télécharge les limites administratives de la base GADM 4.1 pour n'importe
#' quel pays (nécessite le package geodata et une connexion internet).
#' Les fichiers sont gardés en cache dans `dossier`.
#'
#' @param pays Code ISO3 du pays (par exemple "BEN", "SEN", "CIV", "CMR").
#' @param niveau Niveau administratif : 0 (pays), 1 (régions ou départements),
#'   2 (communes ou districts), 3 (arrondissements).
#' @param dossier Dossier de cache.
#' @return Objet `sf` avec les colonnes `id` (code GADM), `nom` et les noms
#'   des niveaux supérieurs.
#' @examples
#' # Téléchargement depuis internet : exemple lancé seulement en session interactive
#' if (interactive()) {
#'   benin <- ge_gadm("BEN", niveau = 1, dossier = tempdir())
#' }
#' @export
ge_gadm <- function(pays, niveau = 1, dossier = tools::R_user_dir("GeoEpiRUC", "cache")) {
  .verifier_paquet("geodata")
  dir.create(dossier, showWarnings = FALSE, recursive = TRUE)
  g <- geodata::gadm(toupper(pays), level = niveau, path = dossier)
  if (is.null(g)) stop("T\u00E9l\u00E9chargement impossible (code pays ou connexion internet ?).", call. = FALSE)
  g <- sf::st_as_sf(g)
  if (niveau == 0) {
    res <- data.frame(id = g$GID_0, nom = g$COUNTRY)
  } else {
    res <- data.frame(id = g[[paste0("GID_", niveau)]], nom = g[[paste0("NAME_", niveau)]])
    for (k in seq_len(niveau - 1)) res[[paste0("niveau_", k)]] <- g[[paste0("NAME_", k)]]
  }
  res$geometry <- sf::st_geometry(g)
  ge_preparer_carte(sf::st_as_sf(res))
}

#' Liste des pays disponibles dans GADM
#'
#' @return `data.frame` avec le nom du pays et son code ISO3.
#' @export
ge_pays <- function() {
  .verifier_paquet("geodata")
  cc <- geodata::country_codes()
  cc <- cc[!is.na(cc$ISO3), c("NAME", "ISO3")]
  cc[order(cc$NAME), ]
}

#' Créer un modèle de saisie à partir d'une carte
#'
#' Produit un tableau avec une ligne par zone (et par période) et des colonnes
#' vides à remplir. Pratique pour saisir ses données avec les bons identifiants.
#'
#' @param carte Objet `sf`.
#' @param id Colonne identifiant de la carte.
#' @param nom Colonne nom de la carte.
#' @param periodes Vecteur de périodes (facultatif).
#' @param variables Noms des colonnes à remplir.
#' @param fichier Chemin d'un fichier CSV à écrire (facultatif).
#' @return Un `data.frame` (invisible si `fichier` est fourni).
#' @export
ge_modele_saisie <- function(carte, id = "id", nom = "nom", periodes = NULL,
                             variables = c("population", "cas"), fichier = NULL) {
  base <- data.frame(id = carte[[id]], nom = carte[[nom]])
  if (!is.null(periodes)) {
    base <- merge(base, data.frame(periode = periodes), by = NULL)
    base <- base[order(base$id, base$periode), ]
  }
  for (v in variables) base[[v]] <- NA
  if (!is.null(fichier)) {
    utils::write.csv2(base, fichier, row.names = FALSE, na = "")
    return(invisible(base))
  }
  base
}

#' Exporter une couche de résultats
#'
#' Enregistre un objet `sf` au format GeoPackage (.gpkg), shapefile (.shp)
#' ou GeoJSON (.geojson), selon l'extension du fichier.
#'
#' @param base Objet `sf`.
#' @param fichier Chemin du fichier de sortie.
#' @export
ge_exporter <- function(base, fichier) {
  sf::st_write(base, fichier, delete_dsn = TRUE, quiet = TRUE)
  invisible(fichier)
}

#' Convertir un tableau de coordonnées en points
#'
#' @param donnees `data.frame` contenant des coordonnées en degrés décimaux.
#' @param lon,lat Noms des colonnes longitude et latitude.
#' @return Objet `sf` de points (WGS84), lignes sans coordonnées retirées.
#' @export
ge_points <- function(donnees, lon = "longitude", lat = "latitude") {
  donnees[[lon]] <- suppressWarnings(as.numeric(donnees[[lon]]))
  donnees[[lat]] <- suppressWarnings(as.numeric(donnees[[lat]]))
  ok <- is.finite(donnees[[lon]]) & is.finite(donnees[[lat]])
  if (!any(ok)) stop("Aucune coordonn\u00E9e valide.", call. = FALSE)
  sf::st_as_sf(donnees[ok, , drop = FALSE], coords = c(lon, lat), crs = 4326, remove = FALSE)
}

#' Compter les points par zone
#'
#' Associe chaque point à la zone qui le contient et compte les points.
#'
#' @param points Objet `sf` de points.
#' @param carte Objet `sf` de polygones.
#' @param id Colonne identifiant de la carte.
#' @return `data.frame` avec `id` et `n_points`.
#' @export
ge_compter_points <- function(points, carte, id = "id") {
  ancien <- sf::sf_use_s2(FALSE)
  on.exit(suppressMessages(sf::sf_use_s2(ancien)))
  idx <- suppressMessages(sf::st_intersects(points, carte))
  zone <- vapply(idx, function(i) if (length(i)) i[1] else NA_integer_, integer(1))
  n <- tabulate(zone[!is.na(zone)], nbins = nrow(carte))
  data.frame(id = carte[[id]], n_points = n)
}

.verifier_paquet <- function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop(sprintf("Le package '%s' est n\u00E9cessaire : install.packages('%s')", p, p), call. = FALSE)
  }
}
