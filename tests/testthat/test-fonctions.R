nc_carte <- function() ge_lire_carte(system.file("shape/nc.shp", package = "sf"))

test_that("ge_lire_carte renvoie une couche en WGS84", {
  nc <- nc_carte()
  expect_s3_class(nc, "sf")
  expect_equal(sf::st_crs(nc)$epsg, 4326L)
  expect_equal(nrow(nc), 100)
})

test_that("ge_joindre calcule les indicateurs à partir de la carte seule", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74",
                  population = "BIR74", autres = "NWBIR74", multiplicateur = 1000)
  expect_true(all(c("cas", "population", "taux", "attendus", "sir", "rr_eb", "prob_eb", "NWBIR74") %in% names(b)))
  expect_equal(sum(b$cas), 667)
  expect_equal(sum(b$attendus), sum(b$cas), tolerance = 1e-8)
  expect_true(all(b$prob_eb >= 0 & b$prob_eb <= 1))
})

test_that("ge_joindre agrège un tableau long et filtre la période", {
  nc <- nc_carte()
  d <- rbind(data.frame(code = nc$FIPSNO, an = 1974, pop = nc$BIR74, n = nc$SID74),
             data.frame(code = nc$FIPSNO, an = 1979, pop = nc$BIR79, n = nc$SID79))
  tout <- ge_joindre(nc, d, "FIPSNO", "code", "NAME", "an", NULL, "n", "pop")
  expect_equal(sum(tout$cas), sum(nc$SID74) + sum(nc$SID79))
  p79 <- ge_joindre(nc, d, "FIPSNO", "code", "NAME", "an", 1979, "n", "pop")
  expect_equal(sum(p79$cas), sum(nc$SID79))
  expect_length(attr(p79, "non_apparies"), 0)
})

test_that("les statistiques spatiales fonctionnent", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
  v <- ge_voisinage(b, "queen")
  expect_s3_class(v, "ge_voisinage")
  m <- ge_moran(b$taux, v, nsim = 99)
  expect_gt(m$I, 0.1)
  l <- ge_lisa(b$taux, v)
  expect_equal(nrow(l), 100)
  expect_true(all(levels(l$type) == names(ge_couleurs_lisa)))
  lp <- ge_lisa(b$taux, v, permutations = TRUE, nsim = 99)
  expect_equal(nrow(lp), 100)
  g <- ge_getis(b$taux, v, ajustement = "holm")
  expect_true(all(g$classe %in% names(ge_couleurs_gi)))
  expect_s3_class(ge_voisinage(b, "knn", k = 5), "ge_voisinage")
  expect_s3_class(ge_voisinage(b, "distance", distance_km = 60), "ge_voisinage")
})

test_that("points, comptage et densité", {
  nc <- nc_carte()
  set.seed(1)
  pts <- data.frame(lon = stats::runif(300, -82, -77), lat = stats::runif(300, 34.5, 36.4))
  p <- ge_points(pts, "lon", "lat")
  n <- ge_compter_points(p, nc, "FIPSNO")
  expect_equal(nrow(n), 100)
  expect_lte(sum(n$n_points), 300)
  r <- ge_densite(p)
  expect_s4_class(r, "SpatRaster")
})

test_that("cartes statiques et classes", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
  expect_s3_class(ge_carte_statique(b, "taux", "fisher", titre = "Test"), "ggplot")
  expect_s3_class(ge_carte_statique(b, "sir", "rr", palette = "RdYlBu (inversée)", etiquettes = TRUE), "ggplot")
  expect_equal(ge_classes(1:10, "rr")[1], 0)
  expect_length(ge_couleurs("Viridis", 5), 5)
  m <- ge_modele_saisie(b, "id", "nom", periodes = 2023:2024)
  expect_equal(nrow(m), 200)
})

test_that("normalisation et jointure robuste", {
  expect_equal(ge_normaliser_id(c("001", " 2 ", "10")), c("1", "2", "10"))
  expect_equal(ge_normaliser_id(c("Kalalé", "KALALE", "Nikki-Ville"), noms = TRUE), c("KALALE", "KALALE", "NIKKIVILLE"))
  nc <- nc_carte()
  d <- data.frame(code = sprintf("%06d", nc$FIPSNO), pop = nc$BIR74, n = nc$SID74)
  b <- ge_joindre(nc, d, "FIPSNO", "code", "NAME", cas = "n", population = "pop")
  expect_equal(sum(!is.na(b$cas)), 100)
  d2 <- data.frame(lieu = toupper(nc$NAME), pop = nc$BIR74, n = nc$SID74)
  b2 <- ge_joindre(nc, d2, "NAME", "lieu", "NAME", cas = "n", population = "pop", jointure_par_nom = TRUE)
  expect_equal(sum(b2$cas), sum(nc$SID74))
})

test_that("intervalles de confiance et standardisation par strates", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
  expect_true(all(b$sir_bas <= b$sir & b$sir <= b$sir_haut, na.rm = TRUE))
  # deux strates : la somme des attendus doit égaler la somme des cas
  nc <- nc_carte()
  d <- rbind(data.frame(id = nc$FIPSNO, strate = "A", pop = nc$BIR74, n = nc$SID74),
             data.frame(id = nc$FIPSNO, strate = "B", pop = nc$BIR79, n = nc$SID79 * 2))
  bs <- ge_joindre(nc, d, "FIPSNO", "id", "NAME", cas = "n", population = "pop", strates = "strate")
  expect_equal(sum(bs$attendus), sum(bs$cas), tolerance = 1e-8)
  expect_match(attr(bs, "standardisation"), "indirecte")
})

test_that("valeurs manquantes exclues de l'autocorrélation", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
  x <- b$taux; x[c(5, 50)] <- NA
  v <- ge_voisinage(b, "queen")
  expect_warning(m <- ge_moran(x, v, nsim = 99), "exclue")
  expect_equal(m$n, 98)
  l <- suppressWarnings(ge_lisa(x, v, ajustement = "fdr"))
  expect_true(is.na(l$type[5]) && !is.na(l$type[6]))
})

test_that("balayage de Kulldorff détecte un agrégat implanté", {
  b <- ge_joindre(nc_carte(), NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
  set.seed(3)
  b$cas <- stats::rpois(nrow(b), b$attendus)
  cible <- c("Wake", "Durham", "Orange", "Johnston", "Chatham")
  b$cas[b$nom %in% cible] <- stats::rpois(5, 3 * b$attendus[b$nom %in% cible])
  s <- ge_scan_kulldorff(b, nsim = 99)
  expect_s3_class(s, "ge_scan")
  expect_lt(s$agregats$p[1], 0.05)
  expect_gte(sum(b$nom[s$zone_agregat %in% 1] %in% cible), 3)
})

test_that("densité en points par km²", {
  set.seed(1)
  p <- ge_points(data.frame(lon = stats::rnorm(500, 2.4, 0.1), lat = stats::rnorm(500, 6.4, 0.1)), "lon", "lat")
  r <- ge_densite(p)
  expect_equal(names(r), "points_par_km2")
  # l'intégrale de l'intensité doit approcher le nombre de points
  r0 <- ge_densite(p); r0[is.na(r0)] <- 0
  total <- sum(terra::values(r0), na.rm = TRUE) * prod(terra::res(r0)) / 1e6
  expect_equal(total, 500, tolerance = 0.05)
})
