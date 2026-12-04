# Validation de GeoEpiRUC contre des implémentations de référence
suppressMessages({library(GeoEpiRUC); library(spdep); library(sf)})
res <- data.frame(Test = character(), Reference = character(), Ecart_max = character(), Verdict = character())
ajouter <- function(test, ref, ecart, ok) {
  res[nrow(res) + 1, ] <<- list(test, ref, ecart, if (ok) "Conforme" else "NON CONFORME")
}
fmt <- function(x) formatC(x, format = "e", digits = 1)

nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
b <- ge_joindre(nc, NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74", multiplicateur = 1000)
v <- ge_voisinage(b, "queen")

# 1. Voisinage : 490 liens attendus pour la contiguïté reine des 100 comtés (spdep, jeu SIDS)
liens <- sum(card(v$nb))
ajouter("Voisinage reine (Caroline du Nord)", "490 liens (documentation spdep)", as.character(abs(liens - 490)), liens == 490)

# 2. Moran global : formule matricielle directe
x <- b$taux; n <- length(x); W <- listw2mat(v$lw); z <- x - mean(x)
I_ref <- (n / sum(W)) * sum(W * outer(z, z)) / sum(z^2)
m <- ge_moran(x, v, nsim = 999)
ajouter("Indice de Moran global", "Formule I = n/S0 x z'Wz / z'z", fmt(abs(m$I - I_ref)), abs(m$I - I_ref) < 1e-10)

# 3. Moran local : formule directe Ii = zi x somme(wij zj) / m2
m2 <- sum(z^2) / n
Ii_ref <- z * as.vector(W %*% z) / m2
l <- ge_lisa(x, v)
ajouter("Indice de Moran local (Ii)", "Formule d'Anselin (1995)", fmt(max(abs(l$Ii - Ii_ref))), max(abs(l$Ii - Ii_ref)) < 1e-10)

# 4. Typologie LISA : comparaison à spdep::hotspot (quadrants sur la moyenne)
lm_ref <- localmoran(x, v$lw)
q <- hotspot(lm_ref, Prname = "Pr(z != E(Ii))", cutoff = 0.05, quadrant.type = "mean", p.adjust = "none")
q <- as.character(q); q[is.na(q)] <- "Non significatif"
q <- c("High-High" = "Haut-Haut", "Low-Low" = "Bas-Bas", "High-Low" = "Haut-Bas", "Low-High" = "Bas-Haut",
       "Non significatif" = "Non significatif")[q]
diff_q <- sum(q != as.character(l$type))
ajouter("Typologie LISA (HH, BB, HB, BH)", "spdep::hotspot()", paste(diff_q, "zone(s) différente(s)"), diff_q == 0)

# 5. Gi* : formule de Getis et Ord (1992), poids binaires avec la zone elle-même
Wb <- listw2mat(nb2listw(include.self(v$nb), style = "B")); xb <- mean(x); s <- sqrt(sum(x^2) / n - xb^2)
wi <- rowSums(Wb); G_ref <- (as.vector(Wb %*% x) - xb * wi) / (s * sqrt((n * rowSums(Wb^2) - wi^2) / (n - 1)))
g <- ge_getis(x, v)
ajouter("Getis-Ord Gi* (score z)", "Formule de Getis et Ord (1992)", fmt(max(abs(g$gi - G_ref))), max(abs(g$gi - G_ref)) < 1e-8)

# 6. Intervalles de confiance exacts du SIR : stats::poisson.test
ic <- t(sapply(seq_len(n), function(i) poisson.test(b$cas[i], b$attendus[i])$conf.int))
e_ic <- max(abs(cbind(b$sir_bas, b$sir_haut) - ic))
ajouter("IC 95 % exacts du SIR", "stats::poisson.test()", fmt(e_ic), e_ic < 1e-8)

# 7. Taux brut et cas attendus
e_t <- max(abs(b$taux - nc$SID74 / nc$BIR74 * 1000))
ajouter("Taux brut pour 1 000", "Calcul direct cas / population", fmt(e_t), e_t < 1e-12)
ajouter("Somme des cas attendus = somme des cas", "Propriété de la standardisation", fmt(abs(sum(b$attendus) - sum(b$cas))), abs(sum(b$attendus) - sum(b$cas)) < 1e-8)

# 8. Bayes empirique : équivalence avec spdep::EBest (estimateur de Marshall, méthode des moments)
eb_ref <- EBest(nc$SID74, nc$BIR74)$estmm / attr(b, "taux_global")
e_eb <- max(abs(b$rr_eb - eb_ref))
ajouter("Risque relatif lissé (Bayes empirique)", "spdep::EBest() (Marshall 1991)", fmt(e_eb), e_eb < 1e-8)

# 9. Bayes empirique : récupération des paramètres sur 200 simulations Gamma-Poisson
set.seed(1); est <- replicate(200, {
  E <- runif(300, 5, 200); th <- rgamma(300, shape = 4, rate = 4); O <- rpois(300, E * th)
  r <- ge_bayes_empirique(O, E); c(r$a, cor(r$rr, th), cor(O / E, th))
})
ajouter("Bayes empirique : paramètre a (vrai = 4)", "Simulation, 200 répétitions",
        sprintf("moyenne estimée %.2f", mean(est[1, ])), abs(mean(est[1, ]) - 4) < 0.4)
ajouter("Bayes empirique : gain sur le SIR brut", "Corrélation avec le vrai risque",
        sprintf("%.3f contre %.3f", mean(est[2, ]), mean(est[3, ])), mean(est[2, ]) > mean(est[3, ]))

# 10. Standardisation indirecte par strates : exemple calculé à la main
carte2 <- nc[1:2, ]; d2 <- data.frame(id = rep(nc$FIPSNO[1:2], each = 2), age = rep(c("jeune", "vieux"), 2),
                                      pop = c(1000, 100, 100, 1000), cas = c(10, 10, 1, 100))
s2 <- ge_joindre(carte2, d2, "FIPSNO", "id", "NAME", cas = "cas", population = "pop", strates = "age")
# taux jeunes = 11/1100 = 0.01 ; vieux = 110/1100 = 0.1 ; E1 = 1000*0.01 + 100*0.1 = 20 ; E2 = 100*0.01 + 1000*0.1 = 101
e_s <- max(abs(s2$attendus - c(20, 101)))
ajouter("Standardisation indirecte par âge", "Exemple calculé à la main", fmt(e_s), e_s < 1e-10)

# 11. Kulldorff : risque d'erreur de 1re espèce (pas d'agrégat simulé)
set.seed(11); p_nul <- replicate(40, { bb <- b; bb$cas <- rpois(n, bb$attendus)
  ge_scan_kulldorff(bb, nsim = 99, n_max = 1, graine = sample.int(1e6, 1))$agregats$p[1] })
ajouter("Kulldorff : faux positifs sous H0", "40 jeux sans agrégat, seuil 5 %",
        sprintf("%d/40 significatifs", sum(p_nul <= 0.05)), sum(p_nul <= 0.05) <= 5)

# 12. Kulldorff : puissance (agrégat de risque 2,5 implanté autour de Wake)
cible <- c("Wake", "Durham", "Orange", "Johnston", "Chatham", "Harnett")
set.seed(12); det <- replicate(20, { bb <- b; bb$cas <- rpois(n, bb$attendus * ifelse(bb$nom %in% cible, 2.5, 1))
  s <- ge_scan_kulldorff(bb, nsim = 99, n_max = 1, graine = sample.int(1e6, 1))
  s$agregats$p[1] <= 0.05 && mean(bb$nom[s$zone_agregat %in% 1] %in% cible) >= 0.5 })
ajouter("Kulldorff : détection d'un agrégat implanté", "20 jeux simulés, RR = 2,5",
        sprintf("%d/20 détectés", sum(det)), sum(det) >= 16)

# 13. Densité : l'intégrale de l'intensité égale le nombre de points
set.seed(13); p <- ge_points(data.frame(lon = rnorm(800, 2.4, 0.15), lat = rnorm(800, 9.3, 0.15)), "lon", "lat")
r <- ge_densite(p, facteur = 1); r[is.na(r)] <- 0
tot <- sum(terra::values(r)) * prod(terra::res(r)) / 1e6
ajouter("Densité par noyau (points par km²)", "Intégrale = nombre de points (800)", sprintf("%.0f", tot), abs(tot - 800) / 800 < 0.05)

# 14. Comptage des points par zone : comparaison à sf::st_join
pts <- ge_points(data.frame(lon = runif(500, -84, -75.5), lat = runif(500, 33.9, 36.6)), "lon", "lat")
cpt <- ge_compter_points(pts, nc, "FIPSNO")
suppressMessages(sf::sf_use_s2(FALSE))
ref <- suppressMessages(lengths(sf::st_intersects(nc, pts)))
ajouter("Comptage des points par zone", "sf::st_intersects()", paste(sum(cpt$n_points != ref), "écart(s)"), all(cpt$n_points == ref))

print(res, row.names = FALSE, right = FALSE)
write.csv(res, file.path(tempdir(), "validation_resultats.csv"), row.names = FALSE)
cat("\nMoran I =", round(m$I, 4), "; p MC =", m$p_mc, "\n")
