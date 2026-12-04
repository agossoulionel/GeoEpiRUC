#' Lissage bayésien empirique (modèle Poisson-Gamma)
#'
#' Modèle de Clayton et Kaldor (1987) : \eqn{O_i \sim Poisson(E_i \theta_i)},
#' \eqn{\theta_i \sim Gamma(a, b)}. Les paramètres a et b sont estimés par la
#' méthode des moments. La loi a posteriori de \eqn{\theta_i} est
#' \eqn{Gamma(a + O_i, b + E_i)}.
#'
#' @param O Cas observés.
#' @param E Cas attendus.
#' @param seuil Seuil de risque relatif pour la probabilité de dépassement.
#' @return Liste : `rr` (risque relatif lissé), `bas` et `haut` (intervalle
#'   de crédibilité à 95 %), `prob_depasse` (P(RR > seuil)), `a` et `b`.
#' @examples
#' ge_bayes_empirique(O = c(2, 10, 50), E = c(5, 8, 40))
#' @export
ge_bayes_empirique <- function(O, E, seuil = 1) {
  ok <- !is.na(O) & !is.na(E) & E > 0
  n <- length(O)
  res <- list(rr = rep(NA_real_, n), bas = rep(NA_real_, n), haut = rep(NA_real_, n),
              prob_depasse = rep(NA_real_, n), a = NA_real_, b = NA_real_)
  if (sum(ok) < 2) return(res)
  smr <- O[ok] / E[ok]
  m <- sum(O[ok]) / sum(E[ok])
  s2 <- sum(E[ok] * (smr - m)^2) / sum(E[ok]) - m / mean(E[ok])
  if (!is.finite(s2) || s2 <= 0) s2 <- 1e-6
  b <- m / s2
  a <- m * b
  res$rr[ok] <- (a + O[ok]) / (b + E[ok])
  res$bas[ok] <- stats::qgamma(0.025, a + O[ok], b + E[ok])
  res$haut[ok] <- stats::qgamma(0.975, a + O[ok], b + E[ok])
  res$prob_depasse[ok] <- stats::pgamma(seuil, a + O[ok], b + E[ok], lower.tail = FALSE)
  res$a <- a
  res$b <- b
  res
}

#' Construire la matrice de voisinage
#'
#' @param base Objet `sf` de polygones (ou de points pour `knn` et `distance`).
#' @param type "queen" (frontière ou sommet commun), "rook" (frontière
#'   commune), "knn" (k plus proches voisins) ou "distance" (voisins à moins
#'   de `distance_km` kilomètres).
#' @param k Nombre de voisins pour "knn".
#' @param distance_km Distance seuil pour "distance".
#' @param style Standardisation des poids ("W" en ligne, "B" binaire).
#' @return Liste : `nb` (voisins), `lw` (poids), `sans_voisin` (nombre de zones
#'   isolées), `type`.
#' @export
ge_voisinage <- function(base, type = c("queen", "rook", "knn", "distance"),
                         k = 4, distance_km = 50, style = "W") {
  type <- match.arg(type)
  ancien <- sf::sf_use_s2(FALSE)
  on.exit(suppressMessages(sf::sf_use_s2(ancien)))
  if (type %in% c("queen", "rook")) {
    nb <- spdep::poly2nb(base, queen = (type == "queen"), snap = 1e-6)
  } else {
    xy <- sf::st_coordinates(suppressWarnings(suppressMessages(
      sf::st_point_on_surface(sf::st_geometry(base)))))
    nb <- if (type == "knn") {
      spdep::knn2nb(spdep::knearneigh(xy, k = k, longlat = TRUE))
    } else {
      spdep::dnearneigh(xy, 0, distance_km, longlat = TRUE)
    }
  }
  lw <- spdep::nb2listw(nb, style = style, zero.policy = TRUE)
  structure(list(nb = nb, lw = lw, sans_voisin = sum(spdep::card(nb) == 0), type = type),
            class = "ge_voisinage")
}

#' @export
print.ge_voisinage <- function(x, ...) {
  cat("Voisinage GeoEpiRUC (", x$type, ") : ", length(x$nb), " zones, ",
      round(mean(spdep::card(x$nb)), 2), " voisins en moyenne, ",
      x$sans_voisin, " zone(s) sans voisin.\n", sep = "")
  invisible(x)
}

# Matrice des distances de grand cercle (km) entre points lon/lat.
.distances_km <- function(xy) {
  rad <- xy * pi / 180
  lon <- rad[, 1]; lat <- rad[, 2]
  dlat <- outer(lat, lat, "-"); dlon <- outer(lon, lon, "-")
  a <- sin(dlat / 2)^2 + outer(cos(lat), cos(lat)) * sin(dlon / 2)^2
  a[a > 1] <- 1
  2 * 6371.0088 * asin(sqrt(a))
}

.ajustements <- c(aucun = "none", fdr = "BH", bonferroni = "bonferroni", holm = "holm")

# Restreint la variable et le voisinage aux zones qui ont une valeur.
.restreindre <- function(x, voisinage) {
  ok <- !is.na(x)
  if (sum(ok) >= 2 && stats::var(x[ok]) == 0) {
    stop("La variable a la m\u00EAme valeur dans toutes les zones : l'autocorr\u00E9lation spatiale n'est pas d\u00E9finie.", call. = FALSE)
  }
  if (all(ok)) return(list(x = x, lw = voisinage$lw, nb = voisinage$nb, ok = ok))
  if (sum(ok) < 3) stop("Moins de 3 zones avec une valeur : calcul impossible.", call. = FALSE)
  warning(sum(!ok), " zone(s) sans valeur exclue(s) du calcul (voisinage restreint aux zones renseign\u00E9es).",
          call. = FALSE)
  list(x = x[ok], lw = spdep::subset.listw(voisinage$lw, ok, zero.policy = TRUE),
       nb = subset(voisinage$nb, ok), ok = ok)
}

#' Indice de Moran global
#'
#' Les zones sans valeur sont exclues et la matrice de voisinage est
#' restreinte aux zones renseignées.
#'
#' @param x Variable numérique (une valeur par zone).
#' @param voisinage Résultat de [ge_voisinage()].
#' @param nsim Nombre de permutations de Monte Carlo.
#' @param alpha Seuil de significativité pour l'interprétation.
#' @return Liste de classe `ge_moran` : `I`, `esperance`, `variance`, `z`,
#'   `p_normal`, `p_mc`, `nsim`, `n`, `interpretation`.
#' @examples
#' nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
#' v <- ge_voisinage(nc, "queen")
#' ge_moran(nc$SID74 / nc$BIR74, v)
#' @export
ge_moran <- function(x, voisinage, nsim = 999, alpha = 0.05) {
  r <- .restreindre(x, voisinage)
  t <- spdep::moran.test(r$x, r$lw, zero.policy = TRUE)
  mc <- spdep::moran.mc(r$x, r$lw, nsim = nsim, zero.policy = TRUE)
  I <- unname(t$estimate[1])
  interp <- if (mc$p.value < alpha) {
    if (I > 0) "Autocorr\u00E9lation spatiale positive significative : les zones aux valeurs proches se regroupent dans l'espace (agr\u00E9gation)."
    else "Autocorr\u00E9lation spatiale n\u00E9gative significative : les zones voisines ont tendance \u00E0 avoir des valeurs oppos\u00E9es (dispersion)."
  } else "Pas d'autocorr\u00E9lation spatiale significative : la r\u00E9partition ne s'\u00E9carte pas d'une distribution al\u00E9atoire."
  structure(list(I = I, esperance = unname(t$estimate[2]), variance = unname(t$estimate[3]),
                 z = unname(t$statistic), p_normal = t$p.value, p_mc = mc$p.value,
                 nsim = nsim, n = length(r$x), interpretation = interp),
            class = "ge_moran")
}

#' @export
print.ge_moran <- function(x, ...) {
  cat(sprintf("Indice de Moran global (%d zones) : I = %.4f (E[I] = %.4f), z = %.3f\n", x$n, x$I, x$esperance, x$z))
  cat(sprintf("p (approximation normale) = %s ; p (Monte Carlo, %d permutations) = %s\n",
              format.pval(x$p_normal, digits = 3), x$nsim, format.pval(x$p_mc, digits = 3)))
  cat(x$interpretation, "\n")
  invisible(x)
}

#' Indicateurs locaux d'association spatiale (LISA)
#'
#' Indice local de Moran (Anselin, 1995) et typologie des agrégats :
#' Haut-Haut, Bas-Bas, Haut-Bas, Bas-Haut ou Non significatif. Les quadrants
#' sont définis par rapport à la moyenne, comme dans GeoDa.
#'
#' @inheritParams ge_moran
#' @param alpha Seuil de significativité.
#' @param permutations Si `TRUE`, p-values par permutations conditionnelles
#'   (plus robustes, plus lentes).
#' @param ajustement Correction des tests multiples : "aucun", "fdr"
#'   (Benjamini-Hochberg), "bonferroni" ou "holm".
#' @return `data.frame` (une ligne par zone, `NA` pour les zones exclues) :
#'   `Ii`, `z_Ii`, `p`, `z`, `lag_z`, `type`.
#' @export
ge_lisa <- function(x, voisinage, alpha = 0.05, permutations = FALSE, nsim = 999,
                    ajustement = c("aucun", "fdr", "bonferroni", "holm")) {
  ajustement <- match.arg(ajustement)
  r <- .restreindre(x, voisinage)
  lm <- if (permutations) {
    spdep::localmoran_perm(r$x, r$lw, nsim = nsim, zero.policy = TRUE)
  } else {
    spdep::localmoran(r$x, r$lw, zero.policy = TRUE)
  }
  col_p <- if ("Pr(z != E(Ii)) Sim" %in% colnames(lm)) "Pr(z != E(Ii)) Sim" else colnames(lm)[5]
  p <- stats::p.adjust(lm[, col_p], method = .ajustements[[ajustement]])
  z <- as.numeric(scale(r$x))
  lag_z <- spdep::lag.listw(r$lw, z, zero.policy = TRUE)
  type <- ifelse(z >= 0 & lag_z >= 0, "Haut-Haut",
          ifelse(z < 0 & lag_z < 0, "Bas-Bas",
          ifelse(z >= 0 & lag_z < 0, "Haut-Bas", "Bas-Haut")))
  type[is.na(p) | p > alpha] <- "Non significatif"
  n <- length(x)
  res <- data.frame(Ii = rep(NA_real_, n), z_Ii = NA_real_, p = NA_real_, z = NA_real_,
                    lag_z = NA_real_, type = factor(NA, levels = names(ge_couleurs_lisa)))
  res$Ii[r$ok] <- lm[, 1]; res$z_Ii[r$ok] <- lm[, 4]; res$p[r$ok] <- p
  res$z[r$ok] <- z; res$lag_z[r$ok] <- lag_z; res$type[r$ok] <- type
  res
}

#' Points chauds et points froids (Getis-Ord Gi*)
#'
#' @inheritParams ge_lisa
#' @return `data.frame` : `gi` (score z), `p` et `classe`.
#' @export
ge_getis <- function(x, voisinage, alpha = 0.05,
                     ajustement = c("aucun", "fdr", "bonferroni", "holm")) {
  ajustement <- match.arg(ajustement)
  r <- .restreindre(x, voisinage)
  lw_self <- spdep::nb2listw(spdep::include.self(r$nb), style = "B", zero.policy = TRUE)
  g <- as.numeric(spdep::localG(r$x, lw_self, zero.policy = TRUE))
  p <- stats::p.adjust(2 * stats::pnorm(-abs(g)), method = .ajustements[[ajustement]])
  classe <- ifelse(p <= alpha & g > 0, "Point chaud", ifelse(p <= alpha & g < 0, "Point froid", "Non significatif"))
  n <- length(x)
  res <- data.frame(gi = rep(NA_real_, n), p = NA_real_,
                    classe = factor(NA, levels = names(ge_couleurs_gi)))
  res$gi[r$ok] <- g; res$p[r$ok] <- p; res$classe[r$ok] <- classe
  res
}

#' Statistique de balayage spatial de Kulldorff
#'
#' Recherche des agrégats (clusters) de risque élevé par la statistique de
#' balayage spatial de Kulldorff (1997), modèle de Poisson : des fenêtres
#' circulaires centrées sur chaque zone grandissent jusqu'à contenir une part
#' maximale des cas attendus ; la fenêtre au rapport de vraisemblance le plus
#' élevé est l'agrégat le plus probable. La significativité est évaluée par
#' simulations de Monte Carlo. Des agrégats secondaires ne chevauchant pas
#' les précédents sont aussi rapportés, comme dans SaTScan.
#'
#' @param base Objet `sf` contenant les cas observés et attendus.
#' @param cas,attendus Noms des colonnes.
#' @param part_max Part maximale des cas attendus dans une fenêtre (0,5 par
#'   défaut, valeur recommandée par Kulldorff).
#' @param nsim Nombre de simulations de Monte Carlo.
#' @param n_max Nombre maximal d'agrégats rapportés.
#' @param graine Graine aléatoire pour la reproductibilité.
#' @return Liste de classe `ge_scan` : `agregats` (tableau des agrégats),
#'   `zone_agregat` (numéro d'agrégat de chaque zone, `NA` sinon), `nsim`.
#' @references Kulldorff M. (1997). A spatial scan statistic.
#'   Communications in Statistics, Theory and Methods, 26(6), 1481-1496.
#' @export
ge_scan_kulldorff <- function(base, cas = "cas", attendus = "attendus", part_max = 0.5,
                              nsim = 999, n_max = 5, graine = 2026) {
  O <- base[[cas]]; E <- base[[attendus]]
  ok <- !is.na(O) & !is.na(E) & E > 0
  if (sum(ok) < 3) stop("Moins de 3 zones avec cas et attendus.", call. = FALSE)
  b <- base[ok, ]; O <- O[ok]; E <- E[ok]
  C <- sum(O); E <- E * C / sum(E)
  n <- length(O)
  xy <- sf::st_coordinates(suppressWarnings(suppressMessages(sf::st_point_on_surface(sf::st_geometry(b)))))
  D <- .distances_km(xy)
  ord <- t(apply(D, 1, order))
  cumE <- t(apply(matrix(E[ord], n, n), 1, cumsum))
  valide <- cumE <= part_max * C
  valide[, 1] <- TRUE
  llr <- function(c, e) {
    v <- ifelse(c > e & c > 0, c * log(c / e) + ifelse(C - c > 0, (C - c) * log((C - c) / (C - e)), 0), 0)
    v[!valide] <- 0
    v
  }
  obs <- llr(t(apply(matrix(O[ord], n, n), 1, cumsum)), cumE)
  set.seed(graine)
  max_sim <- vapply(seq_len(nsim), function(k) {
    Os <- as.vector(stats::rmultinom(1, C, E / C))
    max(llr(t(apply(matrix(Os[ord], n, n), 1, cumsum)), cumE))
  }, numeric(1))

  agregats <- list(); deja <- rep(FALSE, n); zone <- rep(NA_integer_, n)
  candidats <- which(obs > 0, arr.ind = TRUE)
  candidats <- candidats[order(-obs[candidats]), , drop = FALSE]
  for (r in seq_len(nrow(candidats))) {
    i <- candidats[r, 1]; k <- candidats[r, 2]
    membres <- ord[i, seq_len(k)]
    if (any(deja[membres])) next
    L <- obs[i, k]
    p <- (1 + sum(max_sim >= L)) / (nsim + 1)
    cc <- sum(O[membres]); ee <- sum(E[membres])
    j <- length(agregats) + 1
    agregats[[j]] <- data.frame(agregat = j, centre = b$nom[i], n_zones = k,
                                rayon_km = round(D[i, membres[k]], 1), observes = cc,
                                attendus = round(ee, 2), RR = round((cc / ee) / ((C - cc) / (C - ee)), 3),
                                LLR = round(L, 3), p = p)
    deja[membres] <- TRUE
    zone[membres] <- j
    if (j >= n_max) break
  }
  tab <- if (length(agregats)) do.call(rbind, agregats) else
    data.frame(agregat = integer(0), centre = character(0), n_zones = integer(0), rayon_km = numeric(0),
               observes = numeric(0), attendus = numeric(0), RR = numeric(0), LLR = numeric(0), p = numeric(0))
  rownames(tab) <- NULL
  zone_full <- rep(NA_integer_, nrow(base)); zone_full[ok] <- zone
  structure(list(agregats = tab, zone_agregat = zone_full, nsim = nsim), class = "ge_scan")
}

#' @export
print.ge_scan <- function(x, ...) {
  cat("Statistique de balayage de Kulldorff (mod\u00E8le de Poisson,", x$nsim, "simulations)\n")
  if (nrow(x$agregats) == 0) cat("Aucun agr\u00E9gat de risque \u00E9lev\u00E9.\n") else print(x$agregats, row.names = FALSE)
  invisible(x)
}

#' Le package INLA est-il installé ?
#' @export
ge_inla_disponible <- function() requireNamespace("INLA", quietly = TRUE)

#' Modèle bayésien hiérarchique BYM2 (INLA)
#'
#' Ajuste le modèle de Besag-York-Mollié reparamétré (Riebler et al., 2016) :
#' \eqn{O_i \sim Poisson(E_i \theta_i)}, \eqn{\log \theta_i = \beta_0 + X_i\beta + b_i},
#' où \eqn{b_i} combine un effet spatial structuré (ICAR) et un effet non
#' structuré. Des covariables de zone peuvent être ajoutées.
#'
#' @param base Objet `sf` contenant les cas observés et attendus.
#' @param voisinage Résultat de [ge_voisinage()] (contiguïté conseillée).
#' @param cas,attendus Noms des colonnes.
#' @param covariables Noms de colonnes de covariables (facultatif).
#' @param seuil Seuil de risque relatif pour la probabilité de dépassement.
#' @return Liste : `rr`, `bas`, `haut`, `prob_depasse`, `effets_fixes`
#'   (risques relatifs des covariables), `hyperparametres`, `dic`, `waic`,
#'   `modele` (objet INLA).
#' @export
ge_bym2 <- function(base, voisinage, cas = "cas", attendus = "attendus",
                    covariables = NULL, seuil = 1) {
  if (!ge_inla_disponible()) {
    stop("INLA n'est pas install\u00E9. Commande : install.packages('INLA', repos = c(getOption('repos'), ",
         "INLA = 'https://inla.r-inla-download.org/R/stable'), type = 'binary')", call. = FALSE)
  }
  f_graphe <- tempfile(fileext = ".graph")
  spdep::nb2INLA(f_graphe, voisinage$nb)
  graphe <- INLA::inla.read.graph(f_graphe)
  d <- sf::st_drop_geometry(base)
  if (any(is.na(d[[attendus]]) | d[[attendus]] <= 0)) {
    stop("Cas attendus manquants ou nuls pour : ",
         paste(utils::head(base$nom[is.na(d[[attendus]]) | d[[attendus]] <= 0], 10), collapse = ", "),
         ". V\u00E9rifiez la population de ces zones.", call. = FALSE)
  }
  for (v in covariables) {
    if (anyNA(d[[v]])) stop("La covariable '", v, "' a des valeurs manquantes.", call. = FALSE)
  }
  d <- data.frame(O = d[[cas]], E = d[[attendus]], idx = seq_len(nrow(d)),
                  d[, covariables, drop = FALSE])
  if (length(covariables)) {
    for (v in covariables) if (is.numeric(d[[v]])) d[[v]] <- as.numeric(scale(d[[v]]))
  }
  prior <- list(prec = list(prior = "pc.prec", param = c(1, 0.01)),
                phi = list(prior = "pc", param = c(0.5, 2 / 3)))
  termes <- c("1", covariables,
              "f(idx, model = 'bym2', graph = graphe, hyper = prior, scale.model = TRUE, constr = TRUE)")
  formule <- stats::as.formula(paste("O ~", paste(termes, collapse = " + ")))
  environment(formule) <- environment()
  fit <- INLA::inla(formule, family = "poisson", data = d, E = d$E,
                    control.predictor = list(compute = TRUE),
                    control.compute = list(dic = TRUE, waic = TRUE,
                                           return.marginals.predictor = TRUE))
  rr <- fit$summary.fitted.values
  marg <- fit$marginals.linear.predictor
  prob <- if (length(marg) >= nrow(d)) {
    vapply(marg[seq_len(nrow(d))], function(mg) 1 - INLA::inla.pmarginal(log(seuil), mg), numeric(1))
  } else rep(NA_real_, nrow(d))
  fixes <- fit$summary.fixed
  effets <- data.frame(terme = rownames(fixes), RR = exp(fixes$mean),
                       IC95_bas = exp(fixes$`0.025quant`), IC95_haut = exp(fixes$`0.975quant`))
  list(rr = rr$mean, bas = rr$`0.025quant`, haut = rr$`0.975quant`,
       prob_depasse = prob, effets_fixes = effets, hyperparametres = fit$summary.hyperpar,
       dic = fit$dic$dic, waic = fit$waic$waic, modele = fit)
}

#' Densité (intensité) par noyau de points
#'
#' Estime l'intensité des points (nombre de points par km²) par un noyau
#' gaussien. Le calcul est fait dans une projection azimutale équidistante
#' centrée sur les données, pour que la largeur de bande s'exprime en mètres
#' quel que soit l'endroit du globe.
#'
#' @param points Objet `sf` de points, ou `data.frame` avec `lon` et `lat`.
#' @param facteur Multiplicateur de la largeur de bande de référence
#'   (règle de Scott).
#' @param bande_km Largeur de bande imposée en kilomètres (remplace la règle
#'   de référence si fournie).
#' @param n Résolution de la grille.
#' @return `SpatRaster` (terra) d'intensité en points par km², avec
#'   l'attribut `bande_km`.
#' @export
ge_densite <- function(points, facteur = 1, bande_km = NULL, n = 200) {
  if (!inherits(points, "sf")) points <- sf::st_as_sf(points, coords = c("lon", "lat"), crs = 4326)
  points <- points[!sf::st_is_empty(points), ]
  if (nrow(points) < 3) stop("Il faut au moins 3 points.", call. = FALSE)
  ll <- sf::st_coordinates(sf::st_transform(points, 4326))
  proj <- sprintf("+proj=aeqd +lat_0=%f +lon_0=%f +units=m", mean(ll[, 2]), mean(ll[, 1]))
  xy <- sf::st_coordinates(sf::st_transform(points, proj))
  h <- if (!is.null(bande_km)) rep(bande_km * 1000 * 4, 2) else
    facteur * c(MASS::bandwidth.nrd(xy[, 1]), MASS::bandwidth.nrd(xy[, 2]))
  h[!is.finite(h) | h <= 0] <- 1000
  marge <- 0.1 * c(diff(range(xy[, 1])), diff(range(xy[, 2]))) + h / 2
  k <- MASS::kde2d(xy[, 1], xy[, 2], n = n, h = h,
                   lims = c(range(xy[, 1]) + c(-1, 1) * marge[1], range(xy[, 2]) + c(-1, 1) * marge[2]))
  intensite <- k$z * nrow(xy) * 1e6
  r <- terra::rast(t(intensite)[n:1, ], crs = proj,
                   extent = terra::ext(min(k$x), max(k$x), min(k$y), max(k$y)))
  r[r < max(intensite) * 0.02] <- NA
  names(r) <- "points_par_km2"
  attr(r, "bande_km") <- mean(h) / 4 / 1000
  r
}
