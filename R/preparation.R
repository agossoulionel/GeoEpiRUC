#' Normaliser des identifiants de zones
#'
#' Supprime les espaces superflus ; si toutes les valeurs sont numériques,
#' supprime les zéros initiaux ("001" devient "1") ; en mode `noms`, ignore
#' aussi la casse, les accents et la ponctuation ("Kalalé" et "KALALE"
#' deviennent identiques).
#'
#' @param x Vecteur d'identifiants.
#' @param noms Normalisation adaptée aux noms de lieux.
#' @return Vecteur de caractères normalisé.
#' @export
ge_normaliser_id <- function(x, noms = FALSE) {
  x <- trimws(as.character(x))
  if (noms) {
    x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
    x <- toupper(gsub("[^A-Za-z0-9]", "", x))
    return(x)
  }
  num <- suppressWarnings(as.numeric(x))
  if (all(!is.na(num[!is.na(x) & x != ""]))) x <- ifelse(is.na(num), x, format(num, scientific = FALSE, trim = TRUE))
  x
}

#' Joindre des données à une carte
#'
#' Agrège les données par zone sur la période choisie puis les joint à la
#' carte. Les comptages (cas, population) sont additionnés ; les autres
#' indicateurs sont moyennés. Si les colonnes de cas et de population sont
#' fournies, les indicateurs épidémiologiques sont calculés (voir
#' [ge_indicateurs()]). Si une colonne de strates (groupes d'âge, sexe) est
#' fournie, les cas attendus sont obtenus par standardisation indirecte sur
#' les taux spécifiques de chaque strate.
#'
#' @param carte Objet `sf`.
#' @param donnees `data.frame`, ou `NULL` si les variables sont déjà dans la
#'   carte.
#' @param id_carte,id_donnees Colonnes identifiant la zone dans la carte et
#'   dans les données.
#' @param nom_carte Colonne nom de la zone dans la carte.
#' @param temps Colonne de période dans les données (facultatif).
#' @param periode Valeur(s) de période à retenir ; `NULL` pour tout cumuler.
#' @param cas,population Colonnes de comptage (facultatives).
#' @param autres Autres colonnes numériques à joindre (moyennées par zone).
#' @param strates Colonne de strates pour la standardisation indirecte
#'   (facultatif).
#' @param multiplicateur Base d'expression des taux (1e5 = pour 100 000).
#' @param jointure_par_nom Comparer les identifiants comme des noms de lieux
#'   (sans tenir compte des majuscules, accents, espaces et tirets).
#' @return Objet `sf` avec `id`, `nom` et les variables jointes. Les
#'   attributs `non_apparies` et `sans_donnees` listent les problèmes de
#'   jointure.
#' @examples
#' nc <- ge_lire_carte(system.file("shape/nc.shp", package = "sf"))
#' base <- ge_joindre(nc, NULL, id_carte = "FIPSNO", nom_carte = "NAME",
#'                    cas = "SID74", population = "BIR74", multiplicateur = 1000)
#' head(base)
#' @export
ge_joindre <- function(carte, donnees = NULL, id_carte, id_donnees = id_carte,
                       nom_carte = id_carte, temps = NULL, periode = NULL,
                       cas = NULL, population = NULL, autres = NULL, strates = NULL,
                       multiplicateur = 1e5, jointure_par_nom = FALSE) {
  if (is.null(donnees)) donnees <- sf::st_drop_geometry(carte)
  donnees <- as.data.frame(donnees)
  manque <- setdiff(c(id_donnees, temps, cas, population, autres, strates), names(donnees))
  if (length(manque)) stop("Colonnes introuvables dans les donn\u00E9es : ", paste(manque, collapse = ", "), call. = FALSE)
  if (!id_carte %in% names(carte)) stop("Colonne introuvable dans la carte : ", id_carte, call. = FALSE)

  if (!is.null(temps) && !is.null(periode)) {
    donnees <- donnees[as.character(donnees[[temps]]) %in% as.character(periode), , drop = FALSE]
    if (nrow(donnees) == 0) stop("Aucune donn\u00E9e pour la p\u00E9riode choisie.", call. = FALSE)
  }

  cle_carte <- ge_normaliser_id(carte[[id_carte]], jointure_par_nom)
  if (anyDuplicated(cle_carte)) {
    warning("Identifiants en double dans la carte : ",
            paste(utils::head(unique(cle_carte[duplicated(cle_carte)]), 10), collapse = ", "),
            ". Les donn\u00E9es seront attribu\u00E9es \u00E0 chacune de ces zones.", call. = FALSE)
  }
  num <- function(x) if (is.numeric(x)) x else suppressWarnings(as.numeric(gsub(",", ".", gsub("[[:space:]]", "", as.character(x)))))
  cle <- ge_normaliser_id(donnees[[id_donnees]], jointure_par_nom)
  ids <- unique(cle)
  somme <- function(v) as.numeric(tapply(v, factor(cle, levels = ids), sum, na.rm = FALSE))
  moyenne <- function(v) as.numeric(tapply(v, factor(cle, levels = ids), mean, na.rm = TRUE))

  agr <- data.frame(cle = ids)
  if (!is.null(cas)) agr$cas <- somme(num(donnees[[cas]]))
  if (!is.null(population)) agr$population <- somme(num(donnees[[population]]))
  for (a in setdiff(autres, c(cas, population))) agr[[a]] <- moyenne(num(donnees[[a]]))

  # Cas attendus par standardisation indirecte sur les strates
  attendus <- NULL
  if (!is.null(strates) && !is.null(cas) && !is.null(population)) {
    O <- num(donnees[[cas]]); P <- num(donnees[[population]]); s <- as.character(donnees[[strates]])
    taux_s <- tapply(O, s, sum, na.rm = TRUE) / tapply(P, s, sum, na.rm = TRUE)
    agr$attendus <- somme(P * taux_s[s])
    attendus <- "attendus"
  }

  idx <- match(cle_carte, agr$cle)
  base <- sf::st_sf(id = as.character(carte[[id_carte]]),
                    nom = as.character(carte[[nom_carte]]),
                    agr[idx, setdiff(names(agr), "cle"), drop = FALSE],
                    geometry = sf::st_geometry(carte))
  rownames(base) <- NULL

  jointes <- setdiff(names(agr), "cle")
  tab <- sf::st_drop_geometry(base)[, jointes, drop = FALSE]
  sans <- if (length(jointes)) rowSums(!is.na(tab)) == 0 else rep(FALSE, nrow(base))
  non_apparies <- unique(as.character(donnees[[id_donnees]])[!cle %in% cle_carte])

  if (!is.null(cas) && !is.null(population)) {
    base <- ge_indicateurs(base, "cas", "population", multiplicateur, attendus = attendus)
  }
  attr(base, "non_apparies") <- non_apparies
  attr(base, "sans_donnees") <- base$nom[sans]
  attr(base, "standardisation") <- if (is.null(attendus)) "brute" else paste("indirecte par", strates)
  base
}

#' Calculer les indicateurs épidémiologiques par zone
#'
#' Calcule le taux brut et son intervalle de confiance exact à 95 %, les cas
#' attendus (standardisation indirecte sur le taux global, sauf si une
#' colonne `attendus` est fournie), le ratio standardisé d'incidence (SIR)
#' avec son intervalle de confiance exact, et le risque relatif lissé par
#' Bayes empirique avec la probabilité qu'il dépasse `seuil`.
#'
#' Les intervalles de confiance exacts reposent sur la loi de Poisson
#' (méthode de Garwood) : borne basse \eqn{\chi^2_{0.025}(2O)/2}, borne haute
#' \eqn{\chi^2_{0.975}(2O+2)/2}.
#'
#' @param base Objet `sf` ou `data.frame`.
#' @param cas,population Noms des colonnes.
#' @param multiplicateur Base d'expression des taux.
#' @param seuil Seuil de risque relatif pour la probabilité de dépassement.
#' @param attendus Nom d'une colonne de cas attendus déjà calculés
#'   (standardisation par strates) ; `NULL` pour la standardisation sur le
#'   taux global.
#' @return `base` complété des colonnes `taux`, `taux_bas`, `taux_haut`,
#'   `attendus`, `sir`, `sir_bas`, `sir_haut`, `rr_eb`, `rr_eb_bas`,
#'   `rr_eb_haut` et `prob_eb`.
#' @export
ge_indicateurs <- function(base, cas = "cas", population = "population",
                           multiplicateur = 1e5, seuil = 1, attendus = NULL) {
  O <- base[[cas]]
  P <- base[[population]]
  if (any(O < 0, na.rm = TRUE) || any(P < 0, na.rm = TRUE)) {
    stop("Les cas et la population ne peuvent pas \u00EAtre n\u00E9gatifs.", call. = FALSE)
  }
  if (any(O > P, na.rm = TRUE)) {
    warning("Certaines zones ont plus de cas que d'habitants : v\u00E9rifiez les colonnes choisies.", call. = FALSE)
  }
  bas <- ifelse(O > 0, stats::qchisq(0.025, 2 * O) / 2, 0)
  haut <- stats::qchisq(0.975, 2 * O + 2) / 2
  taux_global <- sum(O, na.rm = TRUE) / sum(P[!is.na(O)], na.rm = TRUE)
  ok <- !is.na(P) & P > 0
  base$taux <- ifelse(ok, O / P * multiplicateur, NA)
  base$taux_bas <- ifelse(ok, bas / P * multiplicateur, NA)
  base$taux_haut <- ifelse(ok, haut / P * multiplicateur, NA)
  E <- if (is.null(attendus)) P * taux_global else base[[attendus]]
  base$attendus <- E
  okE <- !is.na(E) & E > 0
  base$sir <- ifelse(okE, O / E, NA)
  base$sir_bas <- ifelse(okE, bas / E, NA)
  base$sir_haut <- ifelse(okE, haut / E, NA)
  eb <- ge_bayes_empirique(O, E, seuil)
  base$rr_eb <- eb$rr
  base$rr_eb_bas <- eb$bas
  base$rr_eb_haut <- eb$haut
  base$prob_eb <- eb$prob_depasse
  attr(base, "taux_global") <- taux_global
  attr(base, "multiplicateur") <- multiplicateur
  base
}
