# ============================================================
# GeoEpi RUC : application d'analyse spatiale sans code
# Package GeoEpiRUC, R Users Community
# ============================================================

library(shiny)
library(bslib)
library(leaflet)
library(GeoEpiRUC)

options(shiny.maxRequestSize = 500 * 1024^2)
suppressMessages(sf::sf_use_s2(FALSE))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || identical(a, "")) b else a
aide <- function(...) tags$p(class = "text-muted small mb-2", ...)
AUCUNE <- "(aucune)"

theme_ruc <- bs_theme(
  version = 5, bootswatch = "flatly",
  primary = "#1B2A4A", secondary = "#C9A227", success = "#2E7D32", danger = "#B2182B",
  base_font = font_collection("Segoe UI", "Helvetica", "Arial", "sans-serif")
)

css <- "
.navbar { border-bottom: 3px solid #C9A227; }
.navbar .nav-link { color: #FFFFFF !important; }
.navbar .nav-link.active { color: #C9A227 !important; font-weight: 600; }
.card-header { font-weight: 600; color: #1B2A4A; }
.nav-tabs .nav-link, .nav-pills .nav-link { color: #1B2A4A !important; }
.nav-tabs .nav-link.active { font-weight: 600; border-bottom: 2px solid #C9A227 !important; }
.etape { font-weight: 700; color: #C9A227; margin-top: .6rem; }
.bslib-value-box { min-height: 105px; }
.pied { font-size: .8rem; color: #6c757d; text-align: center; padding: .5rem; }
"

source("code_r.R", encoding = "UTF-8", local = TRUE)

geodata_ok <- requireNamespace("geodata", quietly = TRUE)
pays_choix <- tryCatch({
  p <- GeoEpiRUC::ge_pays()
  stats::setNames(p$ISO3, paste0(p$NAME, " (", p$ISO3, ")"))
}, error = function(e) c("Bénin (BEN)" = "BEN"))

bouton_code <- function(id) actionButton(id, "Code R de cette étape", icon = icon("code"),
                                         class = "btn-sm btn-outline-secondary w-100 mt-2")

# ============================================================
# Interface
# ============================================================
ui <- page_navbar(
  id = "navbar",
  title = tags$span(tags$b("GeoEpi"), tags$span(" RUC", style = "color:#C9A227;")),
  window_title = "GeoEpi RUC",
  theme = theme_ruc,
  fillable = FALSE,
  header = tags$style(HTML(css)),
  footer = div(class = "pied", "GeoEpi RUC 1.1.1 | Analyse spatiale et cartographie sanitaire | R Users Community"),
  sidebar = sidebar(
    width = 290, open = "desktop",
    title = "Réglages généraux",
    selectInput("periode", "Période analysée", choices = "Toutes"),
    selectInput("multiplicateur", "Taux exprimés pour",
                choices = c("100 habitants (%)" = 100, "1 000 habitants" = 1e3,
                            "10 000 habitants" = 1e4, "100 000 habitants" = 1e5),
                selected = 1e5),
    selectInput("fond", "Fond de carte", choices = ge_fonds),
    hr(),
    uiOutput("resume")
  ),

  # ---------------- 1. Données ----------------
  nav_panel(
    "1. Données", value = "donnees", icon = icon("database"),
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Préparer les données"),
        div(class = "etape", "Étape 1 : la carte"),
        radioButtons("carte_source", NULL,
                     c("Importer un fichier carte" = "fichier",
                       "Limites administratives d'un pays (GADM)" = "gadm",
                       "Jeu d'exemple pour s'exercer" = "exemple")),
        conditionalPanel("input.carte_source == 'fichier'",
          fileInput("f_carte", NULL, multiple = TRUE, buttonLabel = "Parcourir",
                    placeholder = ".shp + .shx + .dbf + .prj, .zip, .geojson, .gpkg"),
          aide("Pour un shapefile, sélectionnez ensemble les fichiers .shp, .shx, .dbf et .prj.")),
        conditionalPanel("input.carte_source == 'gadm'",
          if (!geodata_ok) div(class = "alert alert-warning small",
            tags$b("Le package geodata n'est pas installé : "), "seul le Bénin est proposé et le téléchargement échouera. ",
            "Fermez l'application, exécutez ", tags$code('install.packages("geodata")'), " puis relancez-la."),
          selectizeInput("gadm_pays", "Pays", choices = pays_choix, selected = "BEN"),
          selectInput("gadm_niveau", "Niveau administratif",
                      c("0 : pays" = 0, "1 : régions / départements" = 1,
                        "2 : communes / districts" = 2, "3 : arrondissements" = 3), selected = 1),
          actionButton("gadm_go", "Télécharger les limites", icon = icon("download"),
                       class = "btn-outline-primary w-100"),
          aide("Source : GADM 4.1. Connexion internet nécessaire la première fois.")),
        conditionalPanel("input.carte_source == 'exemple'",
          aide("Mort subite du nourrisson en Caroline du Nord (100 comtés, 1974-1978) : jeu de référence de la cartographie des maladies, fourni avec le package sf.")),

        div(class = "etape", "Étape 2 : les données"),
        radioButtons("donnees_source", NULL,
                     c("Les variables sont déjà dans la carte" = "carte",
                       "Importer un tableau (CSV, Excel, SPSS, Stata)" = "tableau")),
        conditionalPanel("input.donnees_source == 'tableau'",
          fileInput("f_donnees", NULL, accept = c(".csv", ".txt", ".xlsx", ".xls", ".sav", ".dta"),
                    buttonLabel = "Parcourir", placeholder = "Aucun fichier"),
          downloadButton("modele_saisie", "Télécharger un modèle de saisie",
                         class = "btn-sm btn-outline-secondary w-100"),
          aide("Le modèle contient les identifiants et noms des zones de la carte : remplissez-le puis importez-le.")),

        div(class = "etape", "Étape 3 : les colonnes"),
        layout_columns(
          col_widths = c(6, 6),
          selectInput("c_id_carte", "Identifiant (carte)", NULL),
          selectInput("c_nom", "Nom des zones (carte)", NULL)
        ),
        conditionalPanel("input.donnees_source == 'tableau'",
          layout_columns(col_widths = c(6, 6),
            selectInput("c_id_don", "Identifiant (tableau)", NULL),
            selectInput("c_temps", "Période (facultatif)", NULL)),
          layout_columns(col_widths = c(6, 6),
            selectInput("c_strates", "Strates âge / sexe (facultatif)", NULL),
            div(style = "padding-top: 1.9rem;",
                checkboxInput("c_par_nom", "Joindre par nom de lieu", FALSE))),
          aide("Strates : une ligne par zone et par groupe d'âge (ou sexe) permet une standardisation indirecte. Joindre par nom ignore majuscules, accents et tirets.")),
        layout_columns(
          col_widths = c(6, 6),
          selectInput("c_cas", "Nombre de cas (facultatif)", NULL),
          selectInput("c_pop", "Population (facultatif)", NULL)
        ),
        selectizeInput("c_autres", "Autres indicateurs à analyser", NULL, multiple = TRUE,
                       options = list(placeholder = "Prévalence, couverture, revenu...")),
        aide("Les cas et la population permettent de calculer taux, SIR et lissage bayésien. Tout autre indicateur numérique peut être cartographié et analysé."),
        actionButton("valider", "Valider et analyser", icon = icon("check"), class = "btn-primary w-100"),
        bouton_code("code_donnees")
      ),
      navset_card_tab(
        nav_panel("Aperçu de la carte", leafletOutput("carte_apercu", height = "560px")),
        nav_panel("Tableau", DT::DTOutput("tab_brut")),
        nav_panel("Contrôle de la jointure", uiOutput("controle"))
      )
    )
  ),

  # ---------------- 2. Évolution ----------------
  nav_panel(
    "2. Évolution", value = "evolution", icon = icon("chart-line"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Options"),
        selectInput("ev_var", "Indicateur", NULL),
        selectizeInput("ev_zones", "Comparer des zones (6 au plus)", NULL, multiple = TRUE,
                       options = list(maxItems = 6)),
        aide("Nécessite une colonne de période. Pour les cas, la courbe de l'ensemble est la somme des zones ; pour les autres indicateurs, la moyenne."),
        bouton_code("code_evol")
      ),
      div(
        card(card_header("Courbe dans le temps"), plotly::plotlyOutput("courbe", height = "380px")),
        card(card_header("Valeurs par période"), plotly::plotlyOutput("barres", height = "300px"))
      )
    )
  ),

  # ---------------- 3. Cartes ----------------
  nav_panel(
    "3. Cartes", value = "cartes", icon = icon("map"),
    uiOutput("boites"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Paramètres"),
        selectInput("ca_var", "Indicateur", NULL),
        selectInput("ca_methode", "Discrétisation",
                    c("Quantiles" = "quantile", "Seuils naturels (Jenks)" = "fisher",
                      "Intervalles égaux" = "equal", "Valeurs arrondies" = "pretty",
                      "Écart-type" = "sd", "Risque relatif (centré sur 1)" = "rr",
                      "Probabilité" = "prob")),
        sliderInput("ca_n", "Nombre de classes", 3, 9, 5),
        selectInput("ca_palette", "Couleurs", ge_palettes),
        hr(),
        textInput("ca_titre", "Titre (export)", ""),
        textInput("ca_source", "Source (export)", ""),
        checkboxInput("ca_noms", "Afficher le nom des zones (export)", FALSE),
        downloadButton("dl_png", "Carte en image (PNG)", class = "btn-secondary w-100 mb-2"),
        downloadButton("dl_csv", "Résultats (CSV)", class = "btn-outline-primary w-100 mb-2"),
        downloadButton("dl_gpkg", "Couche SIG (GeoPackage)", class = "btn-outline-primary w-100"),
        bouton_code("code_cartes")
      ),
      div(
        card(full_screen = TRUE, card_header(textOutput("ca_titre_affiche")),
             leafletOutput("carte", height = "580px")),
        card(full_screen = TRUE, card_header("Tableau des résultats"), DT::DTOutput("tab_resultats"))
      )
    )
  ),

  # ---------------- 4. Autocorrélation ----------------
  nav_panel(
    "4. Autocorrélation", value = "auto", icon = icon("circle-nodes"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Paramètres"),
        selectInput("au_var", "Variable", NULL),
        selectInput("au_vois", "Voisinage",
                    c("Contiguïté reine (frontière ou sommet)" = "queen",
                      "Contiguïté tour (frontière)" = "rook",
                      "k plus proches voisins" = "knn",
                      "Distance seuil" = "distance")),
        conditionalPanel("input.au_vois == 'knn'", sliderInput("au_k", "k", 2, 12, 4)),
        conditionalPanel("input.au_vois == 'distance'",
                         numericInput("au_dist", "Distance (km)", 50, min = 1)),
        selectInput("au_alpha", "Seuil de significativité", c("5 %" = 0.05, "1 %" = 0.01, "10 %" = 0.1)),
        selectInput("au_nsim", "Permutations", c(499, 999, 9999), selected = 999),
        checkboxInput("au_perm", "LISA par permutations (plus robuste)", FALSE),
        selectInput("au_ajust", "Correction des tests multiples",
                    c("Aucune" = "aucun", "FDR (Benjamini-Hochberg)" = "fdr",
                      "Bonferroni" = "bonferroni", "Holm" = "holm")),
        actionButton("au_go", "Calculer", icon = icon("play"), class = "btn-primary w-100"),
        bouton_code("code_auto")
      ),
      navset_card_tab(
        full_screen = TRUE,
        nav_panel("Moran global",
                  layout_columns(col_widths = c(5, 7), uiOutput("au_moran"),
                                 plotOutput("au_diag", height = "460px"))),
        nav_panel("Carte LISA", leafletOutput("au_lisa", height = "560px")),
        nav_panel("Points chauds (Gi*)", leafletOutput("au_gi", height = "560px")),
        nav_panel("Balayage de Kulldorff",
                  layout_columns(col_widths = c(4, 8),
                    div(
                      aide("Détection d'agrégats de risque élevé (modèle de Poisson, fenêtres circulaires), comme SaTScan. Nécessite les cas et la population."),
                      sliderInput("sc_part", "Taille maximale de fenêtre (% des cas attendus)", 10, 50, 50, step = 5),
                      selectInput("sc_nsim", "Simulations", c(99, 999, 4999), selected = 999),
                      actionButton("sc_go", "Rechercher les agrégats", icon = icon("magnifying-glass"),
                                   class = "btn-primary w-100"),
                      br(), br(), tableOutput("sc_tab")),
                    leafletOutput("sc_carte", height = "560px"))),
        nav_panel("Tableau",
                  downloadButton("dl_lisa", "Carte LISA (PNG)", class = "btn-secondary btn-sm"),
                  downloadButton("dl_gi", "Carte Gi* (PNG)", class = "btn-secondary btn-sm"),
                  downloadButton("dl_au_csv", "Résultats (CSV)", class = "btn-outline-primary btn-sm"),
                  DT::DTOutput("au_tab"))
      )
    )
  ),

  # ---------------- 5. Modélisation bayésienne ----------------
  nav_panel(
    "5. Modélisation bayésienne", value = "bayes", icon = icon("wand-magic-sparkles"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Modèle"),
        uiOutput("ba_condition"),
        radioButtons("ba_modele", NULL,
                     c("Bayes empirique (Poisson-Gamma)" = "eb",
                       "Modèle hiérarchique spatial BYM2 (INLA)" = "bym2")),
        uiOutput("ba_inla"),
        conditionalPanel("input.ba_modele == 'bym2'",
          selectizeInput("ba_cov", "Covariables (facultatif)", NULL, multiple = TRUE),
          aide("Les covariables numériques sont centrées réduites : le RR s'interprète pour une augmentation d'un écart-type.")),
        numericInput("ba_seuil", "Seuil de risque relatif", 1, min = 0.1, max = 5, step = 0.1),
        actionButton("ba_go", "Ajuster le modèle", icon = icon("play"), class = "btn-primary w-100"),
        bouton_code("code_bayes")
      ),
      navset_card_tab(
        full_screen = TRUE,
        nav_panel("SIR brut et RR lissé",
                  layout_columns(col_widths = c(6, 6),
                    card(card_header("SIR brut"), leafletOutput("ba_sir", height = "520px")),
                    card(card_header("Risque relatif lissé"), leafletOutput("ba_rr", height = "520px")))),
        nav_panel("Probabilité de dépassement", leafletOutput("ba_prob", height = "560px")),
        nav_panel("Résultats", uiOutput("ba_resume"),
                  downloadButton("dl_ba_png", "Carte de probabilité (PNG)", class = "btn-secondary btn-sm"),
                  downloadButton("dl_ba_csv", "Résultats (CSV)", class = "btn-outline-primary btn-sm"),
                  DT::DTOutput("ba_tab"))
      )
    )
  ),

  # ---------------- 6. Points ----------------
  nav_panel(
    "6. Points et densité", value = "points", icon = icon("location-dot"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Données ponctuelles"),
        fileInput("f_points", "Fichier de coordonnées GPS", accept = c(".csv", ".txt", ".xlsx", ".xls"),
                  buttonLabel = "Parcourir", placeholder = "CSV ou Excel"),
        selectInput("pt_lon", "Longitude", NULL),
        selectInput("pt_lat", "Latitude", NULL),
        aide("Coordonnées en degrés décimaux (par exemple 2.43 et 6.37)."),
        sliderInput("pt_h", "Largeur du noyau (facteur de la règle de Scott)", 0.2, 3, 1, step = 0.1),
        textOutput("pt_bande"),
        checkboxInput("pt_voir", "Afficher les points", TRUE),
        checkboxInput("pt_dens", "Afficher la densité", TRUE),
        actionButton("pt_compter", "Compter les points par zone", icon = icon("layer-group"),
                     class = "btn-outline-primary w-100"),
        aide("Le nombre de points par zone devient une variable (n_points) utilisable dans les cartes et l'autocorrélation."),
        bouton_code("code_pts")
      ),
      card(full_screen = TRUE, card_header("Carte des points"), leafletOutput("pt_carte", height = "600px"))
    )
  ),

  # ---------------- Code R ----------------
  nav_panel(
    "Code R", value = "code", icon = icon("code"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Le script de votre analyse"),
        aide("Chaque action faite dans l'application ajoute ici le code R équivalent, commenté. Copiez-le dans un script R (Positron ou RStudio) pour refaire exactement la même analyse."),
        aide("Les fichiers importés apparaissent avec leur seul nom : remplacez-le par le chemin complet sur votre ordinateur."),
        tags$button(id = "copier_tout", class = "btn btn-primary w-100 mb-2", icon("copy"), " Copier tout le code",
                    onclick = "navigator.clipboard.writeText(document.getElementById('script_complet').innerText); this.innerHTML = 'Code copié';"),
        downloadButton("dl_script", "Télécharger le script (.R)", class = "btn-outline-primary w-100")
      ),
      card(full_screen = TRUE, card_header("Script R complet"),
           tags$pre(id = "script_complet", style = "white-space: pre-wrap; font-size: 0.85rem; max-height: 75vh; overflow-y: auto;",
                    textOutput("script", inline = TRUE)))
    )
  ),

  # ---------------- Aide ----------------
  nav_panel("Méthodes", value = "aide", icon = icon("book"),
            card(card_body(includeMarkdown("aide.md"))))
)

# ============================================================
# Serveur
# ============================================================
server <- function(input, output, session) {

  rv <- reactiveValues(carte = NULL, donnees = NULL, config = NULL, titre = NULL,
                       auto = NULL, bayes = NULL, scan = NULL, n_points = NULL,
                       carte_info = NULL, source_donnees = NULL, fichier_donnees = NULL,
                       p_auto = NULL, p_scan = NULL, p_bayes = NULL, p_compte = FALSE)
  carte_info <- reactiveVal(NULL)

  erreur <- function(e) {
    showNotification(conditionMessage(e), type = "error", duration = 12)
    NULL
  }

  # ---------- Carte ----------
  carte_brute <- reactiveVal(NULL)

  observeEvent(input$f_carte, {
    carte_brute(tryCatch(ge_lire_carte(input$f_carte$datapath, input$f_carte$name), error = erreur))
    carte_info(list(source = "fichier", fichiers = input$f_carte$name))
  })
  observeEvent(input$gadm_go, {
    carte_brute(tryCatch(withProgress(message = "Téléchargement des limites GADM...",
                                      ge_gadm(input$gadm_pays, as.integer(input$gadm_niveau))),
                         error = erreur))
    carte_info(list(source = "gadm", pays = input$gadm_pays, niveau = as.integer(input$gadm_niveau)))
  })
  observeEvent(input$carte_source, {
    if (input$carte_source == "exemple") {
      carte_brute(ge_lire_carte(system.file("shape/nc.shp", package = "sf")))
      carte_info(list(source = "exemple"))
      updateRadioButtons(session, "donnees_source", selected = "carte")
    } else carte_brute(NULL)
  })

  # ---------- Tableau ----------
  tableau <- reactive({
    if (input$donnees_source == "carte") {
      req(carte_brute())
      return(sf::st_drop_geometry(carte_brute()))
    }
    req(input$f_donnees)
    tryCatch(ge_lire_donnees(input$f_donnees$datapath, input$f_donnees$name), error = erreur)
  })

  devine <- function(cols, motifs, defaut) {
    t <- grep(paste(motifs, collapse = "|"), cols, ignore.case = TRUE, value = TRUE)
    if (length(t)) t[1] else defaut
  }

  observeEvent(carte_brute(), {
    cb <- carte_brute()
    cols <- setdiff(names(cb), attr(cb, "sf_column"))
    ex <- isTRUE(input$carte_source == "exemple")
    updateSelectInput(session, "c_id_carte", choices = cols,
                      selected = if (ex) "FIPSNO" else devine(cols, c("^id$", "^gid", "code", "^id"), cols[1]))
    updateSelectInput(session, "c_nom", choices = cols,
                      selected = if (ex) "NAME" else devine(cols, c("^nom$", "^name", "nom", "name", "libel"), cols[min(2, length(cols))]))
  }, ignoreNULL = TRUE)

  observeEvent(tableau(), {
    d <- tableau()
    cols <- names(d)
    num <- cols[vapply(d, function(x) is.numeric(x) || suppressWarnings(mean(!is.na(as.numeric(as.character(x[!is.na(x)]))))) > 0.9, logical(1))]
    ex <- isTRUE(input$carte_source == "exemple")
    updateSelectInput(session, "c_id_don", choices = cols, selected = devine(cols, c("^id$", "code", "^id"), cols[1]))
    updateSelectInput(session, "c_strates", choices = c(AUCUNE, cols),
                      selected = devine(cols, c("^age", "^âge", "^classe_age", "^groupe_age", "^tranche"), AUCUNE))
    updateSelectInput(session, "c_temps", choices = c(AUCUNE, cols),
                      selected = devine(cols, c("^annee", "^année", "^year", "^periode", "^période", "^mois", "^semaine", "^date"), AUCUNE))
    updateSelectInput(session, "c_cas", choices = c(AUCUNE, num),
                      selected = if (ex) "SID74" else devine(num, c("^cas$", "^cases?$", "^nb_cas", "cas"), AUCUNE))
    updateSelectInput(session, "c_pop", choices = c(AUCUNE, num),
                      selected = if (ex) "BIR74" else devine(num, c("^pop", "effectif", "naissances"), AUCUNE))
    updateSelectizeInput(session, "c_autres", choices = num,
                         selected = if (ex) "NWBIR74" else character(0))
  })

  output$modele_saisie <- downloadHandler(
    filename = function() "modele_saisie.csv",
    content = function(f) {
      req(carte_brute())
      ge_modele_saisie(carte_brute(), input$c_id_carte, input$c_nom, fichier = f)
    }
  )

  # ---------- Validation ----------
  observeEvent(input$valider, {
    if (is.null(carte_brute())) {
      showNotification("Chargez d'abord une carte (étape 1).", type = "warning"); return()
    }
    d <- tableau()
    if (is.null(d)) { showNotification("Chargez les données (étape 2).", type = "warning"); return() }
    na <- function(x) if (is.null(x) || x == AUCUNE || x == "") NULL else x
    cfg <- list(
      id_carte = input$c_id_carte, nom = input$c_nom,
      id_don = if (input$donnees_source == "carte") input$c_id_carte else input$c_id_don,
      temps = if (input$donnees_source == "carte") NULL else na(input$c_temps),
      strates = if (input$donnees_source == "carte") NULL else na(input$c_strates),
      par_nom = isTRUE(input$c_par_nom) && input$donnees_source == "tableau",
      cas = na(input$c_cas), pop = na(input$c_pop), autres = input$c_autres
    )
    if (xor(is.null(cfg$cas), is.null(cfg$pop))) {
      showNotification("Indiquez à la fois les cas et la population pour calculer taux et SIR (ou aucun des deux).",
                       type = "warning")
    }
    if (is.null(cfg$cas) && is.null(cfg$pop) && !length(cfg$autres)) {
      showNotification("Choisissez au moins un indicateur (cas et population, ou autres indicateurs).", type = "error")
      return()
    }
    rv$carte <- carte_brute()
    rv$donnees <- d
    rv$carte_info <- carte_info()
    rv$source_donnees <- input$donnees_source
    rv$fichier_donnees <- if (input$donnees_source == "tableau") input$f_donnees$name else NULL
    rv$p_auto <- NULL; rv$p_scan <- NULL; rv$p_bayes <- NULL; rv$p_compte <- FALSE
    rv$config <- cfg
    rv$n_points <- NULL
    rv$titre <- switch(input$carte_source, exemple = "Exemple : Caroline du Nord",
                       gadm = paste("Limites GADM", input$gadm_pays, "niveau", input$gadm_niveau),
                       fichier = paste("Carte :", paste(input$f_carte$name, collapse = ", ")))
    choix <- "Toutes"
    if (!is.null(cfg$temps)) choix <- c("Toutes", sort(unique(as.character(d[[cfg$temps]]))))
    updateSelectInput(session, "periode", choices = choix, selected = "Toutes")
    nav_select("navbar", "cartes")
  })

  # ---------- Base d'analyse ----------
  base <- reactive({
    req(rv$carte, rv$donnees, rv$config)
    cfg <- rv$config
    periode <- if (is.null(cfg$temps) || input$periode == "Toutes") NULL else input$periode
    b <- tryCatch(withCallingHandlers(
      ge_joindre(rv$carte, rv$donnees, cfg$id_carte, cfg$id_don, cfg$nom, cfg$temps, periode,
                 cas = cfg$cas, population = cfg$pop, autres = cfg$autres, strates = cfg$strates,
                 multiplicateur = as.numeric(input$multiplicateur), jointure_par_nom = cfg$par_nom),
      warning = function(w) {
        showNotification(conditionMessage(w), type = "warning", duration = 10)
        invokeRestart("muffleWarning")
      }), error = erreur)
    req(b)
    if (!is.null(rv$n_points)) {
      b$n_points <- rv$n_points$n_points[match(b$id, as.character(rv$n_points$id))]
      if ("population" %in% names(b)) b$taux_points <- b$n_points / b$population * as.numeric(input$multiplicateur)
    }
    b
  })

  epi <- reactive(!is.null(base()) && all(c("cas", "attendus") %in% names(base())))

  variables <- reactive({
    b <- sf::st_drop_geometry(base())
    v <- names(b)[vapply(b, is.numeric, logical(1))]
    v <- setdiff(v, c("rr_eb_bas", "rr_eb_haut", "taux_bas", "taux_haut", "sir_bas", "sir_haut"))
    stats::setNames(v, vapply(v, function(x) if (x %in% names(ge_libelles)) ge_libelles[[x]] else x, character(1)))
  })

  observeEvent(variables(), {
    v <- variables()
    pref <- if ("taux" %in% v) "taux" else v[1]
    updateSelectInput(session, "ca_var", choices = v, selected = if (isTRUE(isolate(input$ca_var) %in% v)) isolate(input$ca_var) else pref)
    updateSelectInput(session, "au_var", choices = v, selected = if (isTRUE(isolate(input$au_var) %in% v)) isolate(input$au_var) else pref)
    updateSelectInput(session, "ev_var", choices = c(v[v %in% c("cas", "population", "taux")], rv$config$autres))
    autres <- setdiff(v, c("cas", "population", "taux", "attendus", "sir", "rr_eb", "prob_eb", "n_points", "taux_points"))
    updateSelectizeInput(session, "ba_cov", choices = autres)
    updateSelectizeInput(session, "ev_zones", choices = sort(base()$nom), server = TRUE)
  })

  observeEvent(base(), { rv$auto <- NULL; rv$bayes <- NULL; rv$scan <- NULL })

  # ---------- Résumé ----------
  output$resume <- renderUI({
    if (is.null(rv$config)) return(aide("Aucune donnée validée. Commencez par l'onglet 1. Données."))
    b <- base()
    tagList(tags$p(tags$b(rv$titre)),
            tags$p(sprintf("%d zones ; période : %s.", nrow(b), input$periode)),
            if (epi()) tags$p(sprintf("%s cas pour %s habitants ; standardisation %s.",
                                      format(sum(b$cas, na.rm = TRUE), big.mark = " "),
                                      format(sum(b$population, na.rm = TRUE), big.mark = " "),
                                      attr(b, "standardisation") %||% "brute")))
  })

  output$carte_apercu <- renderLeaflet({
    req(carte_brute())
    cb <- carte_brute()
    nom <- if (isTRUE(input$c_nom %in% names(cb))) input$c_nom else names(cb)[1]
    m <- leaflet(cb)
    if (input$fond != "aucun") m <- addProviderTiles(m, input$fond)
    m |> addPolygons(color = "#1B2A4A", weight = 1, fillColor = "#C9A227", fillOpacity = 0.25,
                     label = as.character(cb[[nom]]))
  })

  output$tab_brut <- DT::renderDT({
    DT::datatable(tableau(), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })

  output$controle <- renderUI({
    validate(need(rv$config, "Validez les données pour voir le contrôle de la jointure."))
    b <- base()
    sd <- attr(b, "sans_donnees") %||% character(0)
    na <- attr(b, "non_apparies") %||% character(0)
    statut <- if (length(sd) == 0 && length(na) == 0) "alert alert-success" else "alert alert-warning"
    div(class = statut,
        tags$p(tags$b(sprintf("%d zones sur la carte.", nrow(b)))),
        tags$p(sprintf("Zones sans données : %d %s", length(sd),
                       if (length(sd)) paste0("(", paste(utils::head(sd, 20), collapse = ", "), ")") else "")),
        tags$p(sprintf("Identifiants du tableau absents de la carte : %d %s", length(na),
                       if (length(na)) paste0("(", paste(utils::head(na, 20), collapse = ", "), ")") else "")),
        if (length(sd) || length(na)) tags$p("Vérifiez que les identifiants s'écrivent de la même façon dans la carte et dans le tableau (majuscules, accents, zéros initiaux)."))
  })

  # ---------- Évolution ----------
  serie <- reactive({
    validate(need(rv$config, "Validez d'abord les données."),
             need(!is.null(rv$config$temps), "Indiquez une colonne de période à l'étape 3 pour voir l'évolution."))
    cfg <- rv$config
    d <- rv$donnees
    noms <- stats::setNames(as.character(rv$carte[[cfg$nom]]), as.character(rv$carte[[cfg$id_carte]]))
    num <- function(x) suppressWarnings(as.numeric(as.character(x)))
    out <- data.frame(zone = noms[as.character(d[[cfg$id_don]])], temps = d[[cfg$temps]])
    if (!is.null(cfg$cas)) out$cas <- num(d[[cfg$cas]])
    if (!is.null(cfg$pop)) out$population <- num(d[[cfg$pop]])
    for (a in cfg$autres) out[[a]] <- num(d[[a]])
    out
  })

  agreger_temps <- function(d, var, m) {
    if (var == "taux") {
      a <- stats::aggregate(cbind(cas, population) ~ temps, d, sum)
      a$valeur <- a$cas / a$population * m
    } else if (var %in% c("cas", "population")) {
      a <- stats::aggregate(d[[var]], list(temps = d$temps), sum, na.rm = TRUE)
      names(a)[2] <- "valeur"
    } else {
      a <- stats::aggregate(d[[var]], list(temps = d$temps), mean, na.rm = TRUE)
      names(a)[2] <- "valeur"
    }
    a
  }

  output$courbe <- plotly::renderPlotly({
    d <- serie(); req(input$ev_var)
    m <- as.numeric(input$multiplicateur)
    tab <- cbind(agreger_temps(d, input$ev_var, m)[, c("temps", "valeur")], groupe = "Ensemble")
    for (z in input$ev_zones) {
      dz <- d[d$zone == z & !is.na(d$zone), ]
      if (nrow(dz)) tab <- rbind(tab, cbind(agreger_temps(dz, input$ev_var, m)[, c("temps", "valeur")], groupe = z))
    }
    p <- ggplot2::ggplot(tab, ggplot2::aes(temps, valeur, colour = groupe, group = groupe)) +
      ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 2) +
      ggplot2::scale_colour_manual(values = c("#1B2A4A", "#C9A227", "#B2182B", "#2E7D32", "#6A3D9A", "#E6550D", "#1F78B4")) +
      ggplot2::labs(x = "Période", y = if (input$ev_var %in% names(ge_libelles)) ge_libelles[[input$ev_var]] else input$ev_var, colour = NULL) +
      ggplot2::theme_minimal(base_size = 12)
    if (is.numeric(tab$temps)) p <- p + ggplot2::scale_x_continuous(breaks = sort(unique(tab$temps)))
    plotly::ggplotly(p)
  })

  output$barres <- plotly::renderPlotly({
    d <- serie(); req(input$ev_var)
    a <- agreger_temps(d, input$ev_var, as.numeric(input$multiplicateur))
    p <- ggplot2::ggplot(a, ggplot2::aes(factor(temps), valeur)) +
      ggplot2::geom_col(fill = "#1B2A4A", width = 0.7) +
      ggplot2::labs(x = "Période", y = NULL) + ggplot2::theme_minimal(base_size = 12)
    plotly::ggplotly(p)
  })

  # ---------- Cartes ----------
  observeEvent(input$ca_var, {
    v <- input$ca_var
    if (is.null(v) || v == "") return()
    if (v %in% c("sir", "rr_eb", "rr_bym2")) {
      updateSelectInput(session, "ca_methode", selected = "rr")
      updateSelectInput(session, "ca_palette", selected = "RdYlBu (inversée)")
    } else if (grepl("^prob", v)) {
      updateSelectInput(session, "ca_methode", selected = "prob")
      updateSelectInput(session, "ca_palette", selected = "YlOrRd")
    } else if (isTRUE(input$ca_methode %in% c("rr", "prob"))) {
      updateSelectInput(session, "ca_methode", selected = "quantile")
      updateSelectInput(session, "ca_palette", selected = "YlOrRd")
    }
  })

  infobulle <- reactive(intersect(c(input$ca_var, "cas", "population", "taux", "sir", "rr_eb", "prob_eb", rv$config$autres),
                                  names(base())))

  output$ca_titre_affiche <- renderText({
    req(input$ca_var)
    lib <- names(variables())[variables() == input$ca_var]
    paste0(lib, if (input$ca_var == "taux") paste(" pour", format(as.numeric(input$multiplicateur), big.mark = " ", scientific = FALSE)) else "",
           " | période : ", input$periode)
  })

  output$carte <- renderLeaflet({
    req(base(), input$ca_var %in% names(base()))
    tryCatch(ge_carte(base(), input$ca_var, input$ca_methode, input$ca_n, input$ca_palette,
                      fond = input$fond, infobulle = infobulle()),
             error = erreur)
  })

  output$boites <- renderUI({
    req(base())
    if (!epi()) return(NULL)
    b <- base()
    m <- as.numeric(input$multiplicateur)
    tg <- sum(b$cas, na.rm = TRUE) / sum(b$population[!is.na(b$cas)], na.rm = TRUE) * m
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Cas", format(sum(b$cas, na.rm = TRUE), big.mark = " "),
                theme = value_box_theme(bg = "#1B2A4A", fg = "white"), showcase = icon("users")),
      value_box("Population", format(sum(b$population, na.rm = TRUE), big.mark = " "),
                theme = value_box_theme(bg = "#2C3E66", fg = "white"), showcase = icon("people-group")),
      value_box(paste("Taux global pour", format(m, big.mark = " ", scientific = FALSE)),
                formatC(tg, format = "f", digits = 1, big.mark = " "),
                theme = value_box_theme(bg = "#C9A227", fg = "#1B2A4A"), showcase = icon("percent")),
      value_box("Zones à risque élevé (P > 0,95)", sum(b$prob_eb > 0.95, na.rm = TRUE),
                theme = value_box_theme(bg = "#B2182B", fg = "white"), showcase = icon("triangle-exclamation"))
    )
  })

  resultats <- reactive({
    b <- sf::st_drop_geometry(base())
    num <- vapply(b, is.numeric, logical(1))
    b[num] <- lapply(b[num], function(x) round(x, 4))
    b
  })

  output$tab_resultats <- DT::renderDT({
    DT::datatable(resultats(), rownames = FALSE, filter = "top",
                  options = list(pageLength = 10, scrollX = TRUE))
  })

  nom_fichier <- function(prefixe, ext) paste0(prefixe, "_", gsub("[^A-Za-z0-9]", "", input$periode), "_", format(Sys.Date(), "%Y%m%d"), ".", ext)

  output$dl_png <- downloadHandler(
    filename = function() nom_fichier(paste0("carte_", input$ca_var), "png"),
    content = function(f) {
      p <- ge_carte_statique(base(), input$ca_var, input$ca_methode, input$ca_n, input$ca_palette,
                             titre = input$ca_titre %||% names(variables())[variables() == input$ca_var],
                             sous_titre = paste("Période :", input$periode), source = input$ca_source,
                             etiquettes = input$ca_noms)
      ggplot2::ggsave(f, p, width = 10, height = 8, dpi = 300, bg = "white")
    })
  output$dl_csv <- downloadHandler(
    filename = function() nom_fichier("resultats", "csv"),
    content = function(f) utils::write.csv2(resultats(), f, row.names = FALSE, na = ""))
  output$dl_gpkg <- downloadHandler(
    filename = function() nom_fichier("couche_resultats", "gpkg"),
    content = function(f) {
      b <- base()
      if (!is.null(rv$auto)) { b$lisa <- as.character(rv$auto$lisa$type); b$gi_classe <- as.character(rv$auto$gi$classe) }
      if (!is.null(rv$bayes)) { b$rr_modele <- rv$bayes$rr; b$prob_modele <- rv$bayes$prob_depasse }
      if (!is.null(rv$scan)) b$agregat_kulldorff <- rv$scan$zone_agregat
      ge_exporter(b, f)
    })

  # ---------- Autocorrélation ----------
  observeEvent(input$au_go, {
    req(base(), input$au_var)
    b <- base()
    rv$auto <- tryCatch(withCallingHandlers(withProgress(message = "Calcul en cours...", {
      v <- ge_voisinage(b, input$au_vois, k = input$au_k, distance_km = input$au_dist)
      x <- b[[input$au_var]]
      a <- as.numeric(input$au_alpha)
      rv$p_auto <- list(var = input$au_var, vois = input$au_vois, k = input$au_k, dist = input$au_dist,
                        nsim = as.numeric(input$au_nsim), alpha = a, perm = input$au_perm, ajust = input$au_ajust)
      list(v = v, x = x, var = input$au_var,
           moran = ge_moran(x, v, as.numeric(input$au_nsim), a),
           lisa = suppressWarnings(ge_lisa(x, v, a, input$au_perm, as.numeric(input$au_nsim), input$au_ajust)),
           gi = suppressWarnings(ge_getis(x, v, a, input$au_ajust)))
    }), warning = function(w) {
      showNotification(conditionMessage(w), type = "warning", duration = 10)
      invokeRestart("muffleWarning")
    }), error = erreur)
  })

  output$au_moran <- renderUI({
    validate(need(rv$auto, "Choisissez les paramètres puis cliquez sur Calculer."))
    m <- rv$auto$moran
    tagList(
      value_box("Indice de Moran global (I)", sprintf("%.3f", m$I),
                theme = value_box_theme(bg = "#1B2A4A", fg = "white")),
      tags$table(class = "table table-sm",
        tags$tr(tags$td("Espérance sous H0"), tags$td(sprintf("%.4f", m$esperance))),
        tags$tr(tags$td("Statistique z"), tags$td(sprintf("%.3f", m$z))),
        tags$tr(tags$td("p (approximation normale)"), tags$td(format.pval(m$p_normal, digits = 3))),
        tags$tr(tags$td(sprintf("p (Monte Carlo, %d permutations)", m$nsim)), tags$td(format.pval(m$p_mc, digits = 3))),
        tags$tr(tags$td("Voisinage"), tags$td(sprintf("%s ; %d zone(s) sans voisin", rv$auto$v$type, rv$auto$v$sans_voisin)))),
      tags$p(tags$b("Interprétation : "), m$interpretation),
      tags$p(class = "small", sprintf("LISA : %d zone(s) Haut-Haut, %d Bas-Bas, %d atypique(s) ; Gi* : %d point(s) chaud(s), %d froid(s). Analyse sur %d zones.",
                                      sum(rv$auto$lisa$type == "Haut-Haut", na.rm = TRUE), sum(rv$auto$lisa$type == "Bas-Bas", na.rm = TRUE),
                                      sum(rv$auto$lisa$type %in% c("Haut-Bas", "Bas-Haut")),
                                      sum(rv$auto$gi$classe == "Point chaud", na.rm = TRUE),
                                      sum(rv$auto$gi$classe == "Point froid", na.rm = TRUE), m$n)))
  })

  output$au_diag <- renderPlot({ req(rv$auto); ge_diagramme_moran(rv$auto$lisa, rv$auto$moran$I) })
  output$au_lisa <- renderLeaflet({
    validate(need(rv$auto, "Cliquez sur Calculer."))
    ge_carte_classes(base(), rv$auto$lisa$type, ge_couleurs_lisa, "Agrégats LISA", input$fond)
  })
  output$au_gi <- renderLeaflet({
    validate(need(rv$auto, "Cliquez sur Calculer."))
    ge_carte_classes(base(), rv$auto$gi$classe, ge_couleurs_gi, "Getis-Ord Gi*", input$fond)
  })
  au_table <- reactive({
    req(rv$auto)
    l <- rv$auto$lisa
    data.frame(Zone = base()$nom, Valeur = round(rv$auto$x, 4), I_local = round(l$Ii, 4),
               z = round(l$z_Ii, 3), p = signif(l$p, 3), Type_LISA = l$type,
               Gi_star = round(rv$auto$gi$gi, 3), Classe_Gi = rv$auto$gi$classe)
  })
  output$au_tab <- DT::renderDT(DT::datatable(au_table(), rownames = FALSE, filter = "top",
                                              options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_lisa <- downloadHandler(
    filename = function() nom_fichier("carte_lisa", "png"),
    content = function(f) ggplot2::ggsave(f, ge_carte_statique(base(), classes = rv$auto$lisa$type, couleurs = ge_couleurs_lisa,
      titre = "Agrégats spatiaux (LISA)", sous_titre = paste("Variable :", rv$auto$var, "| période :", input$periode)),
      width = 10, height = 8, dpi = 300, bg = "white"))
  output$dl_gi <- downloadHandler(
    filename = function() nom_fichier("carte_getis_ord", "png"),
    content = function(f) ggplot2::ggsave(f, ge_carte_statique(base(), classes = rv$auto$gi$classe, couleurs = ge_couleurs_gi,
      titre = "Points chauds et points froids (Getis-Ord Gi*)", sous_titre = paste("Variable :", rv$auto$var, "| période :", input$periode)),
      width = 10, height = 8, dpi = 300, bg = "white"))
  output$dl_au_csv <- downloadHandler(filename = function() nom_fichier("autocorrelation", "csv"),
                                      content = function(f) utils::write.csv2(au_table(), f, row.names = FALSE))

  # ---------- Balayage de Kulldorff ----------
  observeEvent(input$sc_go, {
    if (!epi()) { showNotification("Le balayage de Kulldorff nécessite les cas et la population.", type = "warning"); return() }
    rv$scan <- tryCatch(withProgress(message = "Simulations de Monte Carlo...",
                                     ge_scan_kulldorff(base(), part_max = input$sc_part / 100,
                                                       nsim = as.numeric(input$sc_nsim))),
                        error = erreur)
    if (!is.null(rv$scan)) rv$p_scan <- list(part = input$sc_part / 100, nsim = as.numeric(input$sc_nsim))
  })
  output$sc_tab <- renderTable({
    validate(need(rv$scan, "Cliquez sur Rechercher les agrégats."))
    a <- rv$scan$agregats
    if (!nrow(a)) return(data.frame(Message = "Aucun agrégat de risque élevé."))
    data.frame(N = a$agregat, Centre = a$centre, Zones = a$n_zones, `Rayon (km)` = a$rayon_km,
               Obs = a$observes, Att = a$attendus, RR = a$RR, p = format.pval(a$p, digits = 3),
               check.names = FALSE)
  })
  output$sc_carte <- renderLeaflet({
    validate(need(rv$scan, "Cliquez sur Rechercher les agrégats."))
    a <- rv$scan$agregats
    z <- rv$scan$zone_agregat
    sig <- a$agregat[a$p <= 0.05]
    lab <- ifelse(is.na(z), "Hors agrégat",
                  ifelse(z %in% sig, paste0("Agrégat ", z, " (significatif)"), paste0("Agrégat ", z, " (non significatif)")))
    niveaux <- c(paste0("Agrégat ", sig, " (significatif)"), paste0("Agrégat ", setdiff(a$agregat, sig), " (non significatif)"), "Hors agrégat")
    couleurs <- stats::setNames(c(grDevices::hcl.colors(max(1, length(sig)), "Reds 3")[seq_along(sig)],
                                  rep("#FDD49E", length(setdiff(a$agregat, sig))), "#EEEEEE"), niveaux)
    ge_carte_classes(base(), lab, couleurs, "Balayage de Kulldorff", input$fond)
  })

  # ---------- Modélisation bayésienne ----------
  output$ba_condition <- renderUI({
    if (is.null(rv$config)) return(aide("Validez d'abord les données."))
    if (!epi()) return(div(class = "alert alert-warning small",
                           "La modélisation bayésienne demande des comptages : indiquez les colonnes de cas et de population à l'étape 3 des Données."))
    NULL
  })
  output$ba_inla <- renderUI({
    if (ge_inla_disponible()) aide(icon("check"), " INLA est installé : le modèle BYM2 est disponible.")
    else aide(icon("triangle-exclamation"), " INLA n'est pas installé : seul le Bayes empirique est disponible.")
  })

  observeEvent(input$ba_go, {
    req(base())
    if (!epi()) { showNotification("Cas et population nécessaires.", type = "warning"); return() }
    b <- base()
    rv$bayes <- tryCatch(withProgress(message = "Ajustement du modèle...", {
      if (input$ba_modele == "eb") {
        r <- ge_bayes_empirique(b$cas, b$attendus, input$ba_seuil)
        r$nom <- "Bayes empirique (Poisson-Gamma)"
        r$details <- sprintf("Loi a priori Gamma(a = %.2f ; b = %.2f).", r$a, r$b)
      } else {
        v <- ge_voisinage(b, "queen")
        if (v$sans_voisin > 0) showNotification(sprintf("%d zone(s) sans voisin : elles gardent un effet non structuré.", v$sans_voisin), type = "warning")
        r <- ge_bym2(b, v, covariables = input$ba_cov, seuil = input$ba_seuil)
        r$nom <- "Modèle hiérarchique spatial BYM2 (INLA)"
        r$details <- sprintf("DIC = %.1f ; WAIC = %.1f.", r$dic, r$waic)
      }
      r$seuil <- input$ba_seuil
      r
    }), error = erreur)
    if (!is.null(rv$bayes)) rv$p_bayes <- list(modele = input$ba_modele, cov = input$ba_cov, seuil = input$ba_seuil)
  })

  output$ba_sir <- renderLeaflet({
    req(epi())
    ge_carte(base(), "sir", "rr", palette = "RdYlBu (inversée)", fond = input$fond,
             infobulle = c("cas", "attendus", "sir"))
  })
  ba_base <- reactive({
    req(rv$bayes)
    b <- base()
    b$rr_modele <- rv$bayes$rr; b$ic_bas <- rv$bayes$bas; b$ic_haut <- rv$bayes$haut
    b$prob_modele <- rv$bayes$prob_depasse
    b
  })
  output$ba_rr <- renderLeaflet({
    validate(need(rv$bayes, "Cliquez sur Ajuster le modèle."))
    ge_carte(ba_base(), "rr_modele", "rr", palette = "RdYlBu (inversée)", titre = "RR lissé", fond = input$fond,
             infobulle = c("cas", "attendus", "sir", "rr_modele", "ic_bas", "ic_haut"))
  })
  output$ba_prob <- renderLeaflet({
    validate(need(rv$bayes, "Cliquez sur Ajuster le modèle."))
    ge_carte(ba_base(), "prob_modele", "prob", palette = "YlOrRd",
             titre = paste0("P(RR > ", rv$bayes$seuil, ")"), fond = input$fond,
             infobulle = c("cas", "sir", "rr_modele", "prob_modele"))
  })
  output$ba_resume <- renderUI({
    validate(need(rv$bayes, "Cliquez sur Ajuster le modèle."))
    r <- rv$bayes
    tagList(
      tags$h5(r$nom), tags$p(r$details),
      tags$p(sprintf("%d zone(s) ont une probabilité supérieure à 0,95 que le risque relatif dépasse %s.",
                     sum(r$prob_depasse > 0.95, na.rm = TRUE), r$seuil)),
      if (!is.null(r$effets_fixes)) tagList(tags$h6("Effets fixes (risques relatifs)"),
                                           tableOutput("ba_fixes")))
  })
  output$ba_fixes <- renderTable({
    req(rv$bayes$effets_fixes)
    rv$bayes$effets_fixes
  }, digits = 3)
  ba_table <- reactive({
    b <- ba_base()
    data.frame(Zone = b$nom, Cas = b$cas, Attendus = round(b$attendus, 2), SIR = round(b$sir, 3),
               RR_lisse = round(b$rr_modele, 3), IC95_bas = round(b$ic_bas, 3), IC95_haut = round(b$ic_haut, 3),
               P_depassement = round(b$prob_modele, 3))
  })
  output$ba_tab <- DT::renderDT(DT::datatable(ba_table(), rownames = FALSE, filter = "top",
                                              options = list(pageLength = 10, scrollX = TRUE, order = list(list(7, "desc")))))
  output$dl_ba_png <- downloadHandler(
    filename = function() nom_fichier("carte_probabilite", "png"),
    content = function(f) ggplot2::ggsave(f, ge_carte_statique(ba_base(), "prob_modele", "prob", palette = "YlOrRd",
      titre = paste0("Probabilité que le risque relatif dépasse ", rv$bayes$seuil),
      sous_titre = paste(rv$bayes$nom, "| période :", input$periode)), width = 10, height = 8, dpi = 300, bg = "white"))
  output$dl_ba_csv <- downloadHandler(filename = function() nom_fichier("modele_bayesien", "csv"),
                                      content = function(f) utils::write.csv2(ba_table(), f, row.names = FALSE))

  # ---------- Points ----------
  pts_tab <- reactive({
    req(input$f_points)
    tryCatch(ge_lire_donnees(input$f_points$datapath, input$f_points$name), error = erreur)
  })
  observeEvent(pts_tab(), {
    cols <- names(pts_tab())
    updateSelectInput(session, "pt_lon", choices = cols, selected = devine(cols, c("^lon", "^long", "^x$", "lng"), cols[1]))
    updateSelectInput(session, "pt_lat", choices = cols, selected = devine(cols, c("^lat", "^y$"), cols[min(2, length(cols))]))
  })
  pts <- reactive({
    req(pts_tab(), input$pt_lon, input$pt_lat)
    tryCatch(ge_points(pts_tab(), input$pt_lon, input$pt_lat), error = erreur)
  })

  output$pt_carte <- renderLeaflet({
    validate(need(input$f_points, "Importez un fichier de coordonnées GPS (une ligne par cas, par ménage, par formation sanitaire...)."))
    p <- pts(); req(p)
    xy <- sf::st_coordinates(p)
    m <- leaflet()
    if (input$fond != "aucun") m <- addProviderTiles(m, input$fond)
    m <- fitBounds(m, min(xy[, 1]), min(xy[, 2]), max(xy[, 1]), max(xy[, 2]))
    if (!is.null(rv$carte)) m <- addPolygons(m, data = rv$carte, color = "#1B2A4A", weight = 0.7, fill = FALSE)
    if (input$pt_dens && nrow(xy) >= 3) {
      r <- tryCatch(ge_densite(p, input$pt_h), error = erreur)
      if (!is.null(r)) {
        vals <- terra::values(r)
        pal <- colorNumeric("YlOrRd", vals, na.color = "transparent")
        m <- m |> addRasterImage(r, colors = pal, opacity = 0.7, project = TRUE) |>
          addLegend(pal = pal, values = vals, title = "Points par km²", position = "bottomright",
                    labFormat = labelFormat(digits = 3))
      }
    }
    if (input$pt_voir) m <- addCircleMarkers(m, lng = xy[, 1], lat = xy[, 2], radius = 3, stroke = FALSE,
                                             fillColor = "#1B2A4A", fillOpacity = 0.5)
    m
  })

  output$pt_bande <- renderText({
    p <- pts(); req(p, nrow(p) >= 3)
    r <- tryCatch(ge_densite(p, input$pt_h), error = function(e) NULL)
    if (is.null(r)) "" else sprintf("Largeur de bande : %.1f km (écart-type du noyau).", attr(r, "bande_km"))
  })

  # ---------- Code R ----------
  periode_choisie <- reactive(if (is.null(input$periode) || input$periode == "Toutes") NULL else input$periode)
  sections <- reactive({
    ci <- rv$carte_info %||% carte_info()
    src_don <- rv$source_donnees %||% input$donnees_source
    fich_don <- rv$fichier_donnees %||% (if (identical(input$donnees_source, "tableau")) input$f_donnees$name)
    list(
      entete = code_entete(),
      carte = if (!is.null(ci)) code_carte(ci$source, ci$fichiers, ci$pays, ci$niveau),
      donnees = code_donnees(src_don, fich_don),
      jointure = code_jointure(rv$config, periode_choisie(), as.numeric(input$multiplicateur), rv$source_donnees),
      evolution = if (!is.null(rv$config)) code_evolution(rv$config, input$ev_var, as.numeric(input$multiplicateur)),
      cartes = if (!is.null(rv$config)) code_carte_choro(input$ca_var, input$ca_methode, input$ca_n, input$ca_palette, input$fond,
                                                        input$ca_titre, input$ca_source, input$ca_noms, input$periode),
      auto = code_autocorrelation(rv$p_auto),
      scan = code_kulldorff(rv$p_scan),
      bayes = code_bayes(rv$p_bayes),
      points = if (!is.null(input$f_points)) code_points(input$f_points$name, input$pt_lon, input$pt_lat, input$pt_h,
                                                         rv$p_compte, rv$config$id_carte),
      export = code_export(!is.null(rv$config))
    )
  })
  script_complet <- reactive({
    s <- Filter(Negate(is.null), sections())
    paste(unlist(s), collapse = "\n")
  })
  output$script <- renderText(script_complet())
  output$dl_script <- downloadHandler(
    filename = function() paste0("analyse_geoepiruc_", format(Sys.Date(), "%Y%m%d"), ".R"),
    content = function(f) writeLines(enc2utf8(script_complet()), f, useBytes = TRUE))

  montrer_code <- function(titre, ...) {
    txt <- paste(unlist(Filter(Negate(is.null), list(...))), collapse = "\n")
    if (!nzchar(txt)) txt <- "# Faites d'abord cette étape dans l'application : le code apparaîtra ici."
    showModal(modalDialog(
      title = titre, size = "l", easyClose = TRUE,
      tags$pre(id = "code_etape", style = "white-space: pre-wrap; font-size: 0.85rem; max-height: 60vh; overflow-y: auto;", txt),
      footer = tagList(
        tags$button(class = "btn btn-primary", icon("copy"), " Copier",
                    onclick = "navigator.clipboard.writeText(document.getElementById('code_etape').innerText); this.innerHTML = 'Copié';"),
        actionButton("voir_script", "Voir le script complet", class = "btn-outline-primary"),
        modalButton("Fermer"))))
  }
  observeEvent(input$voir_script, { removeModal(); nav_select("navbar", "code") })
  observeEvent(input$code_donnees, { s <- sections(); montrer_code("Code R : importer et joindre les données", s$entete, s$carte, s$donnees, s$jointure) })
  observeEvent(input$code_evol, { montrer_code("Code R : évolution dans le temps", sections()$evolution) })
  observeEvent(input$code_cartes, { montrer_code("Code R : cartes", sections()$cartes, sections()$export) })
  observeEvent(input$code_auto, { s <- sections(); montrer_code("Code R : autocorrélation spatiale", s$auto, s$scan) })
  observeEvent(input$code_bayes, { montrer_code("Code R : modélisation bayésienne", sections()$bayes) })
  observeEvent(input$code_pts, { montrer_code("Code R : points et densité", sections()$points) })

  observeEvent(input$pt_compter, {
    if (is.null(rv$carte)) { showNotification("Validez d'abord une carte de zones dans l'onglet Données.", type = "warning"); return() }
    p <- pts(); req(p)
    rv$n_points <- tryCatch(ge_compter_points(p, rv$carte, rv$config$id_carte), error = erreur)
    if (!is.null(rv$n_points)) {
      rv$p_compte <- TRUE
      showNotification(sprintf("%d points répartis dans les zones : la variable n_points est disponible.",
                               sum(rv$n_points$n_points)), type = "message")
      nav_select("navbar", "cartes")
      updateSelectInput(session, "ca_var", selected = "n_points")
    }
  })
}

shinyApp(ui, server)
