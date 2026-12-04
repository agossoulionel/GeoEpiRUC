# Validation de GeoEpiRUC sous Windows (avec INLA)
library(GeoEpiRUC)
library(INLA)
nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
base <- ge_joindre(nc, NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74",
                   population = "BIR74", autres = "NWBIR74", multiplicateur = 1000)
v <- ge_voisinage(base, "queen")

# 1. Modèle BYM2 avec GeoEpiRUC
m <- ge_bym2(base, v, covariables = "NWBIR74")

# 2. Même modèle écrit directement avec INLA
g <- tempfile(); spdep::nb2INLA(g, v$nb); graphe <- inla.read.graph(g)
d <- data.frame(O = base$cas, E = base$attendus, idx = 1:100, NWBIR74 = as.numeric(scale(base$NWBIR74)))
prior <- list(prec = list(prior = "pc.prec", param = c(1, 0.01)), phi = list(prior = "pc", param = c(0.5, 2/3)))
ref <- inla(O ~ 1 + NWBIR74 + f(idx, model = "bym2", graph = graphe, hyper = prior, scale.model = TRUE, constr = TRUE),
            family = "poisson", data = d, E = E, control.predictor = list(compute = TRUE),
            control.compute = list(return.marginals.predictor = TRUE))
p_ref <- sapply(ref$marginals.linear.predictor, function(mg) 1 - inla.pmarginal(0, mg))

cat("\n=== VALIDATION BYM2 (GeoEpiRUC contre INLA direct) ===\n")
cat("Écart max RR lissé          :", format(max(abs(m$rr - ref$summary.fitted.values$mean)), digits = 3), "\n")
cat("Écart max IC 2,5 %          :", format(max(abs(m$bas - ref$summary.fitted.values$`0.025quant`)), digits = 3), "\n")
cat("Écart max P(RR > 1)         :", format(max(abs(m$prob_depasse - p_ref)), digits = 3), "\n")
cat("Écart RR de la covariable   :", format(abs(m$effets_fixes$RR[2] - exp(ref$summary.fixed$mean[2])), digits = 3), "\n")
cat("Zones avec P > 0,95         :", sum(m$prob_depasse > 0.95), "\n")
cat("Corrélation RR BYM2 / RR Bayes empirique :", round(cor(m$rr, base$rr_eb), 3), "\n")
cat("Part spatiale (phi)         :", round(m$hyperparametres["Phi for idx", "mean"], 3), "\n")

cat("\n=== AUTRES CONTRÔLES SOUS WINDOWS ===\n")
print(ge_moran(base$taux, v, nsim = 999))
print(table(ge_lisa(base$taux, v, ajustement = "fdr")$type))
print(ge_scan_kulldorff(base, nsim = 999))
f <- file.path(tempdir(), "test.png")
ggplot2::ggsave(f, ge_carte_statique(base, "sir", "rr", palette = "RdYlBu (inversée)", titre = "SIR"), width = 9, height = 6, dpi = 150)
cat("Carte exportée :", file.exists(f), "\n")
ge_exporter(base, file.path(tempdir(), "test.gpkg")); cat("GeoPackage exporté :", file.exists(file.path(tempdir(), "test.gpkg")), "\n")
cat("Pays GADM disponibles :", nrow(ge_pays()), "\n")
ben <- ge_gadm("BEN", 2); cat("Communes du Bénin (GADM) :", nrow(ben), "\n")
cat("\nVALIDATION TERMINÉE\n")
