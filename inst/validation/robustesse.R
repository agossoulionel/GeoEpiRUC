# Tests de robustesse de GeoEpiRUC sur des cas difficiles
suppressMessages({library(GeoEpiRUC); library(sf)})
res <- data.frame(Situation = character(), Resultat = character(), Verdict = character())
essai <- function(nom, expr, controle) {
  r <- tryCatch(withCallingHandlers(expr, warning = function(w) invokeRestart("muffleWarning")),
                error = function(e) e)
  if (inherits(r, "error")) { res[nrow(res) + 1, ] <<- list(nom, conditionMessage(r), "ÉCHEC"); return(invisible()) }
  ok <- controle(r)
  res[nrow(res) + 1, ] <<- list(nom, attr(ok, "msg") %||% "", if (isTRUE(ok)) "Réussi" else "ÉCHEC")
}
`%||%` <- function(a, b) if (is.null(a)) b else a
msg <- function(ok, m) structure(ok, msg = m)
tmp <- tempfile("robu_"); dir.create(tmp)
nc_raw <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)

# Formats de carte
st_write(nc_raw, file.path(tmp, "nc.geojson"), quiet = TRUE)
st_write(nc_raw, file.path(tmp, "nc.gpkg"), quiet = TRUE)
dir.create(file.path(tmp, "shp")); st_write(nc_raw, file.path(tmp, "shp", "comtes.shp"), quiet = TRUE)
zipf <- file.path(tmp, "comtes.zip"); old <- setwd(file.path(tmp, "shp")); utils::zip(zipf, list.files(), flags = "-q"); setwd(old)
essai("Carte GeoJSON", ge_lire_carte(file.path(tmp, "nc.geojson")), function(x) msg(nrow(x) == 100, "100 zones"))
essai("Carte GeoPackage", ge_lire_carte(file.path(tmp, "nc.gpkg")), function(x) msg(nrow(x) == 100, "100 zones"))
essai("Shapefile compressé (.zip)", ge_lire_carte(zipf), function(x) msg(nrow(x) == 100, "100 zones"))
fichiers <- list.files(file.path(tmp, "shp"), full.names = TRUE)
essai("Shapefile envoyé en fichiers séparés (noms temporaires)",
      ge_lire_carte(file.path(tmp, "shp", paste0("tmp", seq_along(fichiers))) |> (\(p) { file.copy(fichiers, p); p })(),
                    noms = basename(fichiers)),
      function(x) msg(nrow(x) == 100, "100 zones"))
essai("Shapefile incomplet (sans .dbf)", {
  d <- file.path(tmp, "inc"); dir.create(d); file.copy(fichiers[grepl("shp$|shx$", fichiers)], d)
  ge_lire_carte(list.files(d, pattern = "shp$", full.names = TRUE)) }, function(x) msg(FALSE, "aurait dû échouer"))
res$Verdict[nrow(res)] <- if (grepl("incomplet", res$Resultat[nrow(res)])) "Réussi (message clair)" else res$Verdict[nrow(res)]

# Projection UTM en entrée
essai("Carte en projection UTM (mètres)", ge_lire_carte({ f <- file.path(tmp, "utm.gpkg"); st_write(st_transform(nc_raw, 32617), f, quiet = TRUE); f }),
      function(x) msg(st_crs(x)$epsg == 4326 && abs(st_bbox(x)[["xmin"]] + 84.3) < 0.1, "reprojetée en WGS84"))

# Tableaux : CSV français point-virgule, virgule décimale, encodage Windows, Excel
d <- data.frame(Code = sprintf("%05d", nc_raw$FIPSNO), Commune = nc_raw$NAME, Année = 2024,
                Population = nc_raw$BIR74, Cas = nc_raw$SID74, Couverture = round(runif(100), 3))
f1 <- file.path(tmp, "fr.csv"); write.table(d, f1, sep = ";", dec = ",", row.names = FALSE, fileEncoding = "latin1")
essai("CSV ; avec virgule décimale et encodage Windows", ge_lire_donnees(f1),
      function(x) msg(is.numeric(x$Couverture) && "Année" %in% names(x), "colonnes et accents lus correctement"))
f2 <- file.path(tmp, "tab.txt"); write.table(d, f2, sep = "\t", row.names = FALSE, fileEncoding = "UTF-8")
essai("Fichier texte tabulé UTF-8", ge_lire_donnees(f2), function(x) msg(ncol(x) == 6, "6 colonnes"))
f3 <- file.path(tmp, "d.xlsx")
if (requireNamespace("writexl", quietly = TRUE)) writexl::write_xlsx(d, f3) else f3 <- NULL
if (!is.null(f3)) essai("Fichier Excel", ge_lire_donnees(f3), function(x) msg(nrow(x) == 100, "100 lignes"))
f4 <- file.path(tmp, "d.sav"); haven::write_sav(d, f4)
essai("Fichier SPSS (.sav)", ge_lire_donnees(f4), function(x) msg(nrow(x) == 100, "100 lignes"))

# Jointures difficiles
nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
essai("Identifiants avec zéros initiaux (\"037009\" contre 37009)",
      ge_joindre(nc, ge_lire_donnees(f1), "FIPSNO", "Code", "NAME", cas = "Cas", population = "Population"),
      function(x) msg(sum(!is.na(x$cas)) == 100, "100 zones appariées"))
d5 <- d; d5$Commune <- toupper(iconv(d5$Commune, to = "ASCII//TRANSLIT"))
essai("Jointure par nom (majuscules, sans accents)",
      ge_joindre(nc, d5, "NAME", "Commune", "NAME", cas = "Cas", population = "Population", jointure_par_nom = TRUE),
      function(x) msg(sum(!is.na(x$cas)) == 100, "100 zones appariées"))
d6 <- d[-(1:3), ]; d6 <- rbind(d6, data.frame(Code = "99999", Commune = "Inconnue", Année = 2024, Population = 10, Cas = 1, Couverture = 0.5))
essai("Zones manquantes et identifiant inconnu",
      ge_joindre(nc, d6, "FIPSNO", "Code", "NAME", cas = "Cas", population = "Population"),
      function(x) msg(length(attr(x, "sans_donnees")) == 3 && attr(x, "non_apparies") == "99999", "3 zones sans données et 1 identifiant inconnu signalés"))
nc_dup <- rbind(nc, nc[1, ])
essai("Identifiant en double dans la carte",
      ge_joindre(nc_dup, d, "FIPSNO", "Code", "NAME", cas = "Cas", population = "Population"),
      function(x) msg(nrow(x) == 101 && identical(x$nom[101], x$nom[1]), "101 zones, géométries conservées"))
d7 <- d; d7$Population[5] <- 0; d7$Cas[6] <- NA
essai("Population nulle et cas manquant",
      ge_joindre(nc, d7, "FIPSNO", "Code", "NAME", cas = "Cas", population = "Population"),
      function(x) msg(is.na(x$taux[5]) && is.na(x$sir[6]) && !anyNA(x$sir[-c(5, 6)]), "valeurs NA isolées, le reste calculé"))
d8 <- d; d8$Cas[1] <- d8$Population[1] + 5
essai("Plus de cas que d'habitants (erreur de saisie)", {
  w <- NULL; withCallingHandlers(ge_joindre(nc, d8, "FIPSNO", "Code", "NAME", cas = "Cas", population = "Population"),
                                 warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") }); w },
  function(x) msg(grepl("plus de cas", x), "avertissement émis"))

# Îles (zones sans voisin) et voisinages
b <- ge_joindre(nc, NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
ile <- st_sf(id = "ILE", nom = "Île", cas = 3, population = 2000, geometry = st_sfc(st_buffer(st_point(c(-74, 35)), 0.1), crs = 4326))
bi <- rbind(b[, c("id", "nom", "cas", "population")], ile)
bi <- ge_indicateurs(bi)
essai("Zone isolée (île) : voisinage, Moran, LISA, Gi*", {
  v <- ge_voisinage(bi, "queen"); list(v = v, m = ge_moran(bi$taux, v, 99), l = ge_lisa(bi$taux, v), g = ge_getis(bi$taux, v)) },
  function(x) msg(x$v$sans_voisin == 1 && nrow(x$l) == 101, "1 zone sans voisin gérée"))
essai("Voisinage par distance (km)", ge_voisinage(b, "distance", distance_km = 40),
      function(x) msg(x$sans_voisin >= 0, sprintf("%.1f voisins en moyenne", mean(spdep::card(x$nb)))))
essai("Voisinage k plus proches (k = 6)", ge_voisinage(b, "knn", k = 6),
      function(x) msg(all(spdep::card(x$nb) == 6), "6 voisins par zone"))

# Variable constante et petits effectifs
essai("Variable constante (aucune variance)", ge_moran(rep(1, 100), ge_voisinage(b)),
      function(x) msg(FALSE, "aurait dû échouer"))
res$Verdict[nrow(res)] <- if (grepl("même valeur", res$Resultat[nrow(res)])) "Réussi (message clair)" else "ÉCHEC"
essai("Bayes empirique avec 2 zones seulement", ge_bayes_empirique(c(1, 3), c(2, 2)),
      function(x) msg(all(is.finite(x$rr)), "estimations finies"))

# Points : coordonnées invalides
pts <- data.frame(longitude = c(runif(50, -82, -77), NA, "abc"), latitude = c(runif(50, 34.5, 36.4), 35, 35))
essai("Coordonnées manquantes ou non numériques", ge_points(pts),
      function(x) msg(nrow(x) == 50, "50 points valides conservés"))

# Export
essai("Export GeoPackage, shapefile et GeoJSON", {
  for (e in c("gpkg", "shp", "geojson")) ge_exporter(b, file.path(tmp, paste0("sortie.", e)))
  sapply(c("gpkg", "shp", "geojson"), function(e) nrow(st_read(file.path(tmp, paste0("sortie.", e)), quiet = TRUE))) },
  function(x) msg(all(x == 100), "3 formats relus"))

print(res, row.names = FALSE, right = FALSE)
write.csv(res, file.path(tempdir(), "robustesse_resultats.csv"), row.names = FALSE)
