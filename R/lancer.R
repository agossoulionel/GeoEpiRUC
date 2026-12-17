#' Lancer l'application GeoEpi RUC
#'
#' Ouvre l'application Shiny d'analyse spatiale, utilisable sans écrire de
#' code : import des données, cartes, autocorrélation spatiale, lissage
#' bayésien et densité de points.
#'
#' @param navigateur Ouvrir dans le navigateur web (`TRUE`) ou dans le
#'   panneau Viewer de Positron ou RStudio (`FALSE`).
#' @param port Port local (choisi automatiquement par défaut).
#' @examples
#' if (interactive()) {
#'   lancer_geoepi()
#' }
#' @export
lancer_geoepi <- function(navigateur = TRUE, port = NULL) {
  requis <- c("shiny", "bslib", "DT", "plotly", "markdown")
  manquants <- requis[!vapply(requis, requireNamespace, logical(1), quietly = TRUE)]
  if (length(manquants)) {
    stop("Packages n\u00E9cessaires \u00E0 l'application : install.packages(c(",
         paste0('"', manquants, '"', collapse = ", "), "))", call. = FALSE)
  }
  dossier <- system.file("app", package = "GeoEpiRUC")
  if (!nzchar(dossier)) stop("Application introuvable : r\u00E9installez GeoEpiRUC.", call. = FALSE)
  ouvrir <- if (isTRUE(navigateur)) TRUE else {
    viewer <- getOption("viewer")
    if (is.function(viewer)) function(url) viewer(url) else getOption("shiny.launch.browser", TRUE)
  }
  shiny::runApp(dossier, launch.browser = ouvrir, port = port, display.mode = "normal")
}
