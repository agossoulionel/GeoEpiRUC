#' GeoEpiRUC : analyse spatiale et cartographie sanitaire sans code
#'
#' Le package propose deux façons de travailler :
#' \itemize{
#'   \item dans un script R, avec les fonctions `ge_*` : [ge_lire_carte()],
#'     [ge_lire_donnees()], [ge_gadm()], [ge_joindre()], [ge_indicateurs()],
#'     [ge_carte()], [ge_carte_statique()], [ge_voisinage()], [ge_moran()],
#'     [ge_lisa()], [ge_getis()], [ge_bayes_empirique()], [ge_bym2()],
#'     [ge_points()], [ge_compter_points()], [ge_densite()], [ge_exporter()] ;
#'   \item sans code, dans l'application : [lancer_geoepi()].
#' }
#' @keywords internal
"_PACKAGE"

# Packages utilisés par l'application Shiny (inst/app). Les référencer ici
# garantit qu'ils sont installés avec GeoEpiRUC.
.paquets_application <- function() {
  list(shiny::runApp, bslib::page_navbar, DT::datatable, plotly::ggplotly,
       markdown::markdownToHTML)
}
