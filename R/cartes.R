#' Couleurs des typologies LISA et Gi*
#' @export
ge_couleurs_lisa <- c("Haut-Haut" = "#B2182B", "Bas-Bas" = "#2166AC",
                      "Haut-Bas" = "#EF8A62", "Bas-Haut" = "#67A9CF",
                      "Non significatif" = "#EEEEEE")

#' @rdname ge_couleurs_lisa
#' @export
ge_couleurs_gi <- c("Point chaud" = "#D7301F", "Point froid" = "#0570B0",
                    "Non significatif" = "#EEEEEE")

#' Palettes proposées
#' @export
ge_palettes <- c("YlOrRd", "Reds", "OrRd", "YlGnBu", "Blues", "Greens", "Purples",
                 "Viridis", "RdYlBu (invers\u00E9e)", "Spectral (invers\u00E9e)", "RdYlGn (invers\u00E9e)")

#' Fonds de carte proposés
#' @export
ge_fonds <- c("Gris clair" = "Esri.WorldGrayCanvas", "OpenStreetMap" = "OpenStreetMap",
              "Imagerie satellite" = "Esri.WorldImagery", "Topographie" = "Esri.WorldTopoMap",
              "Aucun" = "aucun")

#' Calculer les bornes de classes
#'
#' @param x Variable numérique.
#' @param methode "quantile", "fisher" (Jenks), "equal", "pretty", "sd",
#'   "rr" (bornes fixes centrées sur 1 pour les risques relatifs) ou "prob"
#'   (bornes de probabilité).
#' @param n Nombre de classes.
#' @return Vecteur de bornes croissantes.
#' @export
ge_classes <- function(x, methode = "quantile", n = 5) {
  if (methode == "rr") return(c(0, 0.5, 0.8, 0.95, 1.05, 1.25, 2, Inf))
  if (methode == "prob") return(c(0, 0.2, 0.5, 0.8, 0.95, 1))
  x <- x[is.finite(x)]
  if (length(unique(x)) < 2) return(sort(unique(c(x, x + 1))))
  n <- min(n, length(unique(x)))
  unique(suppressWarnings(classInt::classIntervals(x, n = n, style = methode)$brks))
}

.bornes_finies <- function(br, x) {
  mx <- max(c(x, br[is.finite(br)]), na.rm = TRUE)
  br[is.infinite(br)] <- mx * 1.001 + 1e-9
  unique(sort(br))
}

#' Générer une palette de couleurs
#' @param palette Nom de palette (voir [ge_palettes]).
#' @param n Nombre de couleurs.
#' @export
ge_couleurs <- function(palette, n) {
  if (palette == "Viridis") return(grDevices::hcl.colors(n, "viridis", rev = TRUE))
  inverse <- grepl("invers", palette)
  nom <- trimws(sub("\\(.*\\)", "", palette))
  maxi <- RColorBrewer::brewer.pal.info[nom, "maxcolors"]
  cols <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(maxi, nom))(n)
  if (inverse) rev(cols) else cols
}

.fmt <- function(x, d = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = d, big.mark = " "))

.etiquettes <- function(base, variables) {
  df <- sf::st_drop_geometry(base)
  lignes <- vapply(seq_len(nrow(df)), function(i) {
    corps <- vapply(variables, function(v) {
      val <- df[[v]][i]
      paste0(.libelle(v), " : ", if (is.numeric(val)) .fmt(val, if (v %in% c("cas", "population", "n_points")) 0 else 2) else as.character(val))
    }, character(1))
    paste0("<b>", df$nom[i], "</b><br/>", paste(corps, collapse = "<br/>"))
  }, character(1))
  lapply(lignes, htmltools::HTML)
}

#' Libellés lisibles des variables calculées
#' @export
ge_libelles <- c(cas = "Cas", population = "Population", taux = "Taux brut",
                 attendus = "Cas attendus", sir = "SIR", rr_eb = "RR liss\u00E9 (Bayes empirique)",
                 rr_eb_bas = "RR liss\u00E9, IC 2,5 %", rr_eb_haut = "RR liss\u00E9, IC 97,5 %",
                 prob_eb = "P(RR > seuil), Bayes empirique", rr_bym2 = "RR liss\u00E9 (BYM2)",
                 prob_bym2 = "P(RR > seuil), BYM2", n_points = "Nombre de points",
                 taux_points = "Points pour la population", rr_modele = "RR liss\u00E9",
                 ic_bas = "IC 95 %, borne basse", ic_haut = "IC 95 %, borne haute",
                 prob_modele = "P(RR > seuil)", taux_bas = "Taux, IC 2,5 %",
                 taux_haut = "Taux, IC 97,5 %", sir_bas = "SIR, IC 2,5 %", sir_haut = "SIR, IC 97,5 %")

.libelle <- function(v) if (v %in% names(ge_libelles)) ge_libelles[[v]] else v

.fond <- function(m, fond) {
  if (identical(fond, "aucun")) m else leaflet::addProviderTiles(m, fond)
}

#' Carte choroplèthe interactive
#'
#' @param base Objet `sf`.
#' @param variable Nom de la variable à cartographier.
#' @param methode,n Discrétisation (voir [ge_classes()]).
#' @param palette Palette (voir [ge_palettes]).
#' @param titre Titre de la légende.
#' @param fond Fond de carte (voir [ge_fonds]).
#' @param infobulle Variables affichées au survol.
#' @return Objet `leaflet`.
#' @examples
#' \dontrun{
#' nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
#' base <- ge_joindre(nc, NULL, "FIPSNO", nom_carte = "NAME", cas = "SID74", population = "BIR74")
#' ge_carte(base, "sir", methode = "rr", palette = "RdYlBu (inversée)")
#' }
#' @export
ge_carte <- function(base, variable, methode = "quantile", n = 5, palette = "YlOrRd",
                     titre = .libelle(variable), fond = "Esri.WorldGrayCanvas",
                     infobulle = variable) {
  x <- base[[variable]]
  bornes <- .bornes_finies(ge_classes(x, methode, n), x)
  pal <- leaflet::colorBin(ge_couleurs(palette, length(bornes) - 1), domain = x,
                           bins = bornes, na.color = "#CCCCCC")
  leaflet::leaflet(base) |>
    .fond(fond) |>
    leaflet::addPolygons(
      fillColor = pal(x), fillOpacity = 0.8, color = "#555555", weight = 0.6,
      label = .etiquettes(base, unique(infobulle)),
      highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#1B2A4A", bringToFront = TRUE)
    ) |>
    leaflet::addLegend(pal = pal, values = x, title = titre, opacity = 0.9, position = "bottomright",
                       labFormat = leaflet::labelFormat(digits = 2, big.mark = " ")) |>
    leaflet::addScaleBar(position = "bottomleft")
}

#' Carte interactive de classes (LISA, Gi*, typologies)
#'
#' @param base Objet `sf`.
#' @param classes Vecteur de classes (une par zone).
#' @param couleurs Vecteur nommé de couleurs.
#' @param titre Titre de la légende.
#' @param fond Fond de carte.
#' @export
ge_carte_classes <- function(base, classes, couleurs, titre = "", fond = "Esri.WorldGrayCanvas") {
  classes <- as.character(classes)
  pal <- leaflet::colorFactor(unname(couleurs), levels = names(couleurs), na.color = "#BDBDBD")
  leaflet::leaflet(base) |>
    .fond(fond) |>
    leaflet::addPolygons(
      fillColor = pal(classes), fillOpacity = 0.85, color = "#555555", weight = 0.6,
      label = lapply(sprintf("<b>%s</b><br/>%s", base$nom, ifelse(is.na(classes), "Sans donn\u00E9e", classes)), htmltools::HTML),
      highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#1B2A4A", bringToFront = TRUE)
    ) |>
    leaflet::addLegend(colors = unname(couleurs), labels = names(couleurs), title = titre,
                       opacity = 0.9, position = "bottomright") |>
    leaflet::addScaleBar(position = "bottomleft")
}

#' Carte statique pour publication ou rapport
#'
#' Produit une carte `ggplot2` avec légende, titre, flèche du nord
#' simplifiée et source, prête à être enregistrée avec `ggplot2::ggsave()`.
#'
#' @param base Objet `sf`.
#' @param variable Variable numérique à cartographier (ou `NULL` si `classes`).
#' @param methode,n,palette Discrétisation et couleurs.
#' @param classes,couleurs Pour une carte de classes (LISA, Gi*).
#' @param titre,sous_titre,source Textes.
#' @param etiquettes Afficher le nom des zones.
#' @export
ge_carte_statique <- function(base, variable = NULL, methode = "quantile", n = 5,
                              palette = "YlOrRd", classes = NULL, couleurs = NULL,
                              titre = "", sous_titre = "", source = "",
                              etiquettes = FALSE) {
  if (is.null(classes)) {
    x <- base[[variable]]
    bornes <- .bornes_finies(ge_classes(x, methode, n), x)
    f <- function(v) format(signif(v, 3), big.mark = " ", decimal.mark = ",", trim = TRUE, scientific = FALSE)
    etiq <- paste(f(bornes[-length(bornes)]), "\u00E0", f(bornes[-1]))
    classes <- cut(x, bornes, include.lowest = TRUE, labels = etiq)
    couleurs <- stats::setNames(ge_couleurs(palette, nlevels(classes)), levels(classes))
    nom_legende <- .libelle(variable)
  } else {
    classes <- factor(classes, levels = names(couleurs))
    nom_legende <- NULL
  }
  base$classe_carte <- classes
  bb <- sf::st_bbox(base)
  p <- ggplot2::ggplot(base) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$classe_carte), colour = "grey35", linewidth = 0.15) +
    ggplot2::scale_fill_manual(values = couleurs, drop = FALSE, na.value = "grey85", name = nom_legende) +
    ggplot2::annotate("text", x = bb[["xmax"]], y = bb[["ymax"]], label = "N\n\u2191",
                      hjust = 1, vjust = 1, size = 4.5, fontface = "bold", colour = "grey20") +
    ggplot2::labs(title = titre, subtitle = sous_titre,
                  caption = paste(c(source, "R\u00E9alis\u00E9 avec GeoEpiRUC"), collapse = "  |  ")) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(legend.position = "right",
                   plot.title = ggplot2::element_text(face = "bold", colour = "#1B2A4A"),
                   plot.caption = ggplot2::element_text(colour = "grey45", size = 8),
                   plot.margin = ggplot2::margin(10, 10, 10, 10))
  # Échelle graphique (longueur arrondie, environ 1/5 de la largeur de la carte)
  lat0 <- (bb[["ymin"]] + bb[["ymax"]]) / 2
  km_deg <- 111.32 * cos(lat0 * pi / 180)
  largeur_km <- (bb[["xmax"]] - bb[["xmin"]]) * km_deg
  cible <- largeur_km / 5
  pas <- 10^floor(log10(cible))
  long_km <- pas * c(1, 2, 5)[max(which(c(1, 2, 5) * pas <= cible))]
  x0 <- bb[["xmin"]]; y0 <- bb[["ymin"]] - 0.04 * (bb[["ymax"]] - bb[["ymin"]])
  x1 <- x0 + long_km / km_deg
  p <- p +
    ggplot2::annotate("segment", x = x0, xend = x1, y = y0, yend = y0, linewidth = 1, colour = "grey20") +
    ggplot2::annotate("segment", x = c(x0, x1), xend = c(x0, x1), y = y0, yend = y0 + 0.012 * (bb[["ymax"]] - bb[["ymin"]]),
                      colour = "grey20") +
    ggplot2::annotate("text", x = (x0 + x1) / 2, y = y0, vjust = -0.6, size = 3, colour = "grey20",
                      label = paste(format(long_km, big.mark = " "), "km"))
  if (etiquettes) {
    pts <- suppressWarnings(sf::st_point_on_surface(base))
    p <- p + ggplot2::geom_sf_text(data = pts, ggplot2::aes(label = .data$nom), size = 2.2, colour = "grey15")
  }
  p
}

#' Diagramme de Moran
#'
#' @param lisa Résultat de [ge_lisa()].
#' @param I Indice de Moran global (pour le titre).
#' @export
ge_diagramme_moran <- function(lisa, I = NULL) {
  ggplot2::ggplot(lisa, ggplot2::aes(.data$z, .data$lag_z)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
    ggplot2::geom_point(ggplot2::aes(colour = .data$type), size = 2.4, alpha = 0.85) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#1B2A4A", linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = ge_couleurs_lisa, drop = FALSE, name = "Type LISA") +
    ggplot2::labs(x = "Valeur standardis\u00E9e", y = "Moyenne standardis\u00E9e des voisins",
                  title = if (!is.null(I)) sprintf("Diagramme de Moran (I = %.3f)", I) else "Diagramme de Moran") +
    ggplot2::theme_minimal(base_size = 12)
}

#' @importFrom rlang .data
NULL
