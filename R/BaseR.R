# ---------------------------------------------------------------------------
# BaseR.R : l'interface graphique (le « gadget »)
#
# Organisation, sur le modèle de questionr::irec() :
#   - ui     : ce que l'on voit (onglets, listes, cases à cocher)
#   - server : ce qui se passe quand on clique (calculs, génération du code)
# Le code R lui-même est écrit par BaseR_code() (fichier BaseR_code.R).
# ---------------------------------------------------------------------------

#' Petite icône (i) avec une bulle d'aide au survol de la souris
#'
#' On utilise l'attribut HTML "title", affiché par tous les navigateurs : pas de
#' dépendance supplémentaire, et rien à calculer.
#' @noRd
aide <- function(texte) {
  shiny::tags$span(
    shiny::icon("circle-info"),
    title = texte,
    style = "color:#2c7fb8; cursor:help; margin-left:4px;"
  )
}

TEXTE_FORMATS <- paste(
  "numeric : variable continue (âge, revenu, nombre de livres) ; on peut calculer moyenne, médiane...",
  "factor : variable catégorielle, avec des modalités ordonnées (sexe, PCS, fréquence) ; indispensable pour les tableaux croisés, l'ACM et les régressions.",
  "character : du texte (réponses libres, identifiants) ; pas d'ordre entre les valeurs.",
  "garder : ne rien changer.",
  "Attention : une variable codée 1, 2, 3... n'est pas forcément continue. Vérifiez dans le dictionnaire des codes.",
  sep = "\n\n"
)

TEXTE_DESIGN <- paste(
  "Un design (plan de sondage) est une base de données accompagnée de ses pondérations.",
  "Les fonctions de survey (svytable, svymean, tbl_svysummary...) l'utilisent pour calculer des résultats pondérés.",
  "survey : syntaxe classique. srvyr : même objet, mais utilisable avec filter(), mutate(), summarise()...",
  sep = "\n\n"
)

#' Construire une base de travail en « clic-bouton »
#'
#' Ouvre une interface pour : chercher et sélectionner des variables (par leur
#' nom ou leur intitulé), voir leur distribution et leurs valeurs manquantes,
#' choisir leur format, les renommer, et obtenir soit une base de données,
#' soit un design pondéré. L'interface génère le code correspondant, qui est
#' inséré dans le script à la fermeture.
#'
#' @param data une base de données (data frame). Si elle est absente,
#'   l'interface propose les fichiers de données trouvés dans le dossier du
#'   projet et ses sous-dossiers (le code d'import est ajouté au code
#'   généré), ainsi que les bases déjà présentes dans l'environnement.
#' @param executer si TRUE, le code est aussi exécuté à la fermeture (les
#'   objets sont créés dans l'environnement global)
#' @return le code généré, de manière invisible
#' @examples
#' \dontrun{
#' load("Data/pcf18.rdata")
#' d <- tt
#' BaseR(d)
#' }
#' @export
BaseR <- function(data = NULL, executer = TRUE) {
  data_name_init <- if (!is.null(data)) deparse(substitute(data)) else NULL

  bases_dispo <- function() {
    objs <- ls(envir = .GlobalEnv)
    objs[vapply(objs, function(o) is.data.frame(get(o, envir = .GlobalEnv)), logical(1))]
  }
  # fichiers de données du projet (seulement si aucune base n'est passée)
  fichiers <- if (is.null(data_name_init)) fichiers_donnees() else character(0)
  if (is.null(data_name_init) && length(bases_dispo()) == 0 && length(fichiers) == 0) {
    stop("Aucune base de données dans l'environnement, et aucun fichier de données ",
         "(.rdata, .rds, .csv, .xlsx, .sav, .dta) dans le dossier du projet (", getwd(), ").")
  }
  pk <- packages_fonction("BaseR")

  # Page de démarrage : où est la base ?
  bloc_source <- NULL
  if (is.null(data_name_init)) {
    choix_source <- c(
      if (length(fichiers) > 0) c("Un fichier du dossier du projet (à importer)" = "fichier"),
      if (length(bases_dispo()) > 0) c("Une base déjà chargée dans R" = "env")
    )
    bloc_source <- shiny::tagList(
      shiny::h4("Quelle base de données voulez-vous utiliser ?"),
      shiny::radioButtons(
        "source", NULL, choices = choix_source, width = "100%",
        # base déjà chargée si elle existe ; sinon, le fichier du projet
        selected = if ("env" %in% choix_source) "env" else "fichier"
      ),
      shiny::conditionalPanel(
        "input.source == 'fichier'",
        shiny::selectInput(
          "fichier",
          shiny::tagList("Fichier trouvé dans le dossier du projet", aide(paste0(
            "EasyR cherche les fichiers .rdata, .rds, .csv, .xlsx, .sav, .dta et .sas7bdat ",
            "dans le dossier du projet RStudio et ses sous-dossiers (", normalizePath("."), "). ",
            "Le code d'import est ajouté en tête du code généré."))),
          # par défaut, le plus gros fichier (en général, l'enquête elle-même)
          choices = fichiers, selected = fichiers[which.max(file.size(fichiers))], width = "100%"
        ),
        shiny::uiOutput("ui_objet"),
        shiny::textInput("nom_import", shiny::tagList("Nom de la base dans R", aide("Le nom sous lequel la base importée sera enregistrée dans R. Dans les cours : d.")), value = "d"),
        shiny::uiOutput("info_import")
      ),
      shiny::conditionalPanel(
        "input.source == 'env'",
        shiny::selectInput("data_name", "Base déjà chargée dans R", choices = bases_dispo())
      ),
      shiny::hr()
    )
  }

  # ------------------------------------------------------------------ UI
  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML("
      .raison { color: #666; font-size: 0.85em; margin-top: -8px; margin-bottom: 12px; }
      .ligne-var { border-bottom: 1px solid #eee; padding-top: 6px; }
      pre { white-space: pre-wrap; }
    "))),
    miniUI::gadgetTitleBar(
      "Construire une base de travail",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      # --- Onglet 0 : la base de départ et les packages
      onglet_packages(pk, titre = "0. Démarrage", avant = bloc_source),
      # --- Onglet 1 : sélection
      miniUI::miniTabPanel(
        "1. Variables", icon = shiny::icon("magnifying-glass"),
        miniUI::miniContentPanel(
          shiny::uiOutput("rappel_base"),
          shiny::selectizeInput(
            "vars",
            shiny::tagList(
              "Variables à garder",
              aide("Tapez une partie du nom de la variable ou de son intitulé (si la base est étiquetée avec labelled). Vous pouvez en sélectionner autant que nécessaire ; la croix retire une variable.")
            ),
            choices = NULL, multiple = TRUE, width = "100%",
            options = list(placeholder = "Rechercher : b2, age, musique...", plugins = list("remove_button"))
          ),
          shiny::h5("Vue d'ensemble des variables sélectionnées"),
          shiny::tableOutput("table_meta"),
          shiny::hr(),
          shiny::selectInput("var_detail", "Voir la distribution de :", choices = NULL),
          shiny::fluidRow(
            shiny::column(5, shiny::tableOutput("detail_table")),
            shiny::column(7, shiny::plotOutput("detail_plot", height = "220px"))
          )
        )
      ),
      # --- Onglet 2 : formats
      miniUI::miniTabPanel(
        "2. Formats", icon = shiny::icon("shapes"),
        miniUI::miniContentPanel(
          shiny::h5("Format de chaque variable", aide(TEXTE_FORMATS)),
          shiny::p(shiny::em("Par défaut, rien n'est modifié. Une suggestion est proposée pour chaque variable, avec sa justification : vérifiez-la avec le dictionnaire des codes, puis appliquez-la variable par variable, ou toutes d'un coup.")),
          shiny::actionButton("appliquer_sugg", "Appliquer toutes les suggestions", icon = shiny::icon("wand-magic-sparkles")),
          shiny::actionButton("tout_garder", "Tout remettre sur « garder »"),
          shiny::br(), shiny::br(),
          shiny::uiOutput("ui_formats")
        )
      ),
      # --- Onglet 3 : noms
      miniUI::miniTabPanel(
        "3. Noms", icon = shiny::icon("pen"),
        miniUI::miniContentPanel(
          shiny::h5("Renommer les variables", aide("Laissez le nom tel quel pour ne pas renommer. Évitez les espaces et les accents : un nom court et parlant (freqjv, pcs_menage) est plus facile à manipuler. Les intitulés longs se mettent plutôt en étiquettes de variables (labelled).")),
          shiny::uiOutput("ui_noms"),
          shiny::uiOutput("alerte_noms")
        )
      ),
      # --- Onglet 4 : sortie
      miniUI::miniTabPanel(
        "4. Sortie", icon = shiny::icon("database"),
        miniUI::miniContentPanel(
          shiny::radioButtons(
            "sortie",
            shiny::tagList("Que voulez-vous obtenir ?", aide(TEXTE_DESIGN)),
            choices = c(
              "Une base de données non pondérée (data frame)" = "df",
              "Un design pondéré (survey)" = "survey",
              "Un design pondéré (srvyr, syntaxe tidyverse)" = "srvyr"
            )
          ),
          shiny::textInput("out_name", "Nom de la nouvelle base", value = "d2"),
          shiny::conditionalPanel(
            "input.sortie != 'df'",
            shiny::selectInput("poids", shiny::tagList("Variable de pondération", aide("Dans PCF 2018 : pond. Elle est ajoutée automatiquement à la base si vous ne l'avez pas sélectionnée.")), choices = NULL),
            shiny::selectInput("strates", shiny::tagList("Strates (facultatif)", aide("Seulement si l'enquête a un plan de sondage stratifié et fournit la variable de strate. Laissez vide pour PCF 2018.")), choices = NULL),
            shiny::textInput("design_name", "Nom du design", value = "dw")
          ),
          shiny::checkboxInput("executer", "Exécuter aussi le code (import, base de travail) en fermant la fenêtre", value = executer)
        )
      ),
      # --- Onglet 5 : code
      miniUI::miniTabPanel(
        "5. Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::p("Voici le code correspondant à vos choix. En cliquant sur ", shiny::strong("Terminé"), ", il sera inséré dans votre script."),
          shiny::verbatimTextOutput("code")
        )
      )
    )
  )

  # -------------------------------------------------------------- SERVER
  server <- function(input, output, session) {

    # packages cochés dans l'onglet 0
    pkgs_sel <- shiny::reactive(packages_choisis(input, pk))

    # La base de départ : passée à BaseR(), importée d'un fichier, ou déjà chargée
    depuis_fichier <- shiny::reactive(is.null(data_name_init) && identical(input$source, "fichier"))

    # pour un .rdata : les bases (data frames) qu'il contient
    objets_rdata <- shiny::reactive({
      f <- shiny::req(input$fichier)
      if (extension(f) %in% c("rdata", "rda")) tryCatch(bases_rdata(f), error = function(e) character(0)) else NULL
    })
    output$ui_objet <- shiny::renderUI({
      o <- objets_rdata()
      if (length(o) <= 1) return(NULL)
      shiny::selectInput("objet_rdata", "Base contenue dans le fichier", choices = o)
    })
    objet_import <- shiny::reactive({
      o <- objets_rdata()
      if (length(o) == 0) return(NULL)
      if (length(o) == 1) o else shiny::req(input$objet_rdata)
    })

    nom_base <- shiny::reactive({
      if (!is.null(data_name_init)) return(data_name_init)
      if (depuis_fichier()) {
        n <- trimws(input$nom_import)
        return(if (nzchar(n)) n else "d")
      }
      shiny::req(input$data_name)
    })

    code_import_r <- shiny::reactive({
      if (!depuis_fichier()) return("")
      code_import(shiny::req(input$fichier), nom = nom_base(), objet = objet_import())
    })

    # lecture du fichier, gardée en mémoire tant que le fichier ne change pas
    lecture <- shiny::reactive({
      if (!depuis_fichier()) return(NULL)
      f <- shiny::req(input$fichier)
      o <- objet_import()
      tryCatch(
        list(df = lire_fichier(f, nom = "base_importee", objet = o), erreur = NULL),
        error = function(e) list(df = NULL, erreur = conditionMessage(e))
      )
    })

    base <- shiny::reactive({
      if (!is.null(data)) return(data)
      if (depuis_fichier()) {
        l <- lecture()
        shiny::validate(shiny::need(is.null(l$erreur), l$erreur))
        shiny::validate(shiny::need(is.data.frame(l$df), "Ce fichier ne contient pas de base de données (data frame)."))
        return(l$df)
      }
      get(nom_base(), envir = .GlobalEnv)
    })
    # identifiant de la base, pour la mémoire des descriptions
    id_base <- shiny::reactive({
      if (depuis_fichier()) paste(input$fichier, objet_import(), sep = "::") else nom_base()
    })

    output$info_import <- shiny::renderUI({
      l <- lecture()
      if (is.null(l)) return(NULL)
      if (!is.null(l$erreur)) return(shiny::div(style = "color:#b30000;", l$erreur))
      df <- l$df
      alerte <- if (exists(nom_base(), envir = .GlobalEnv)) {
        shiny::p(style = "color:#b35900;", sprintf("Attention : un objet %s existe déjà dans R ; il sera remplacé.", nom_base()))
      }
      shiny::tagList(
        shiny::p(shiny::icon("circle-check", style = "color:#2ca25f;"),
                 sprintf(" %s lignes et %s variables. Code d'import :", format(nrow(df), big.mark = " "), ncol(df))),
        shiny::pre(code_import_r()),
        alerte
      )
    })

    output$rappel_base <- shiny::renderUI({
      if (!is.null(data_name_init)) return(NULL)
      shiny::p(shiny::em(sprintf(
        "Base de départ : %s (%s). Pour en changer : onglet 0. Démarrage.",
        nom_base(), if (depuis_fichier()) paste("importée de", input$fichier) else "déjà chargée dans R"
      )))
    })

    # Liste des variables pour la recherche : nom + intitulé.
    # Calcul très léger (on ne lit que les attributs), même avec 2000 variables.
    shiny::observe({
      df <- base()
      labs <- vapply(df, var_label_or_empty, character(1))
      etiquettes <- ifelse(labs == "", names(df), paste0(names(df), " — ", labs))
      shiny::updateSelectizeInput(
        session, "vars",
        choices = stats::setNames(names(df), etiquettes),
        server = TRUE
      )
      num <- names(df)[vapply(df, is.numeric, logical(1))]
      shiny::updateSelectInput(session, "poids", choices = num, selected = if ("pond" %in% num) "pond" else num[1])
      shiny::updateSelectInput(session, "strates", choices = c("(aucune)" = "", names(df)))
    })

    # Les descriptions ne sont calculées que pour les variables sélectionnées,
    # et gardées en mémoire (cache) pour ne pas être recalculées à chaque clic.
    cache <- new.env()
    metas <- shiny::reactive({
      vars <- input$vars
      if (length(vars) == 0) return(list())
      df <- base()
      cle_base <- id_base()
      stats::setNames(lapply(vars, function(v) {
        cle <- paste(cle_base, v, sep = "::")
        if (is.null(cache[[cle]])) cache[[cle]] <- BaseR_meta(df[[v]])
        cache[[cle]]
      }), vars)
    })

    output$table_meta <- shiny::renderTable({
      m <- metas()
      if (length(m) == 0) return(NULL)
      data.frame(
        Variable = names(m),
        Intitulé = vapply(m, `[[`, "", "label"),
        Format = vapply(m, `[[`, "", "classe"),
        `Valeurs différentes` = vapply(m, `[[`, 0L, "n_dist"),
        `NA (%)` = vapply(m, function(x) x$pct_na, numeric(1)),
        Suggestion = vapply(m, `[[`, "", "suggestion"),
        check.names = FALSE
      )
    }, striped = TRUE, spacing = "xs")

    shiny::observe({
      shiny::updateSelectInput(session, "var_detail", choices = input$vars,
                               selected = shiny::isolate(input$var_detail))
    })

    output$detail_table <- shiny::renderTable({
      v <- shiny::req(input$var_detail)
      BaseR_apercu(base()[[v]])
    }, spacing = "xs")

    output$detail_plot <- shiny::renderPlot({
      v <- shiny::req(input$var_detail)
      x <- base()[[v]]
      if (!is.null(attr(x, "labels", exact = TRUE)) && requireNamespace("labelled", quietly = TRUE)) x <- labelled::to_factor(x)
      graphics::par(mar = c(4, 4, 1, 1))
      if (is.numeric(x) && length(unique(x[!is.na(x)])) > 12) {
        graphics::hist(x, main = "", xlab = v, col = "steelblue", border = "white")
      } else {
        tab <- utils::head(sort(table(x), decreasing = TRUE), 15)
        graphics::barplot(tab, las = 2, col = "steelblue", border = NA, cex.names = 0.7)
      }
    })

    # Identifiant d'input pour une variable : son numéro de colonne
    # (les noms peuvent contenir des accents ou des espaces)
    id_var <- function(prefixe, v) paste0(prefixe, match(v, names(base())))

    output$ui_formats <- shiny::renderUI({
      m <- metas()
      if (length(m) == 0) return(shiny::p("Sélectionnez d'abord des variables (onglet 1)."))
      lapply(names(m), function(v) {
        id <- id_var("fmt_", v)
        actuel <- shiny::isolate(input[[id]])
        shiny::div(
          class = "ligne-var",
          shiny::fluidRow(
            shiny::column(4, shiny::strong(v), shiny::br(), shiny::span(m[[v]]$label, style = "font-size:0.85em;")),
            shiny::column(3, paste0("Actuel : ", m[[v]]$classe), shiny::br(),
                          shiny::span(sprintf("%s valeurs, %s %% de NA", m[[v]]$n_dist, m[[v]]$pct_na), style = "font-size:0.85em;")),
            shiny::column(5, shiny::selectInput(
              id, NULL,
              choices = c("garder", "numeric", "factor", "character"),
              selected = if (is.null(actuel)) "garder" else actuel,
              width = "100%"
            ))
          ),
          shiny::div(
            class = "raison",
            if (m[[v]]$suggestion != "garder") shiny::strong(paste0("Suggestion : ", m[[v]]$suggestion, ". ")),
            m[[v]]$raison
          )
        )
      })
    })

    output$ui_noms <- shiny::renderUI({
      vars <- input$vars
      if (length(vars) == 0) return(shiny::p("Sélectionnez d'abord des variables (onglet 1)."))
      lapply(vars, function(v) {
        id <- id_var("nom_", v)
        actuel <- shiny::isolate(input[[id]])
        shiny::fluidRow(
          shiny::column(4, shiny::strong(v)),
          shiny::column(8, shiny::textInput(id, NULL, value = if (is.null(actuel)) v else actuel, width = "100%"))
        )
      })
    })

    shiny::observeEvent(input$appliquer_sugg, {
      m <- metas()
      for (v in names(m)) shiny::updateSelectInput(session, id_var("fmt_", v), selected = m[[v]]$suggestion)
    })
    shiny::observeEvent(input$tout_garder, {
      for (v in input$vars) shiny::updateSelectInput(session, id_var("fmt_", v), selected = "garder")
    })

    choix_formats <- shiny::reactive({
      vars <- input$vars
      stats::setNames(vapply(vars, function(v) {
        f <- input[[id_var("fmt_", v)]]
        if (is.null(f)) "garder" else f
      }, character(1)), vars)
    })

    choix_noms <- shiny::reactive({
      vars <- input$vars
      stats::setNames(vapply(vars, function(v) {
        n <- input[[id_var("nom_", v)]]
        if (is.null(n)) v else n
      }, character(1)), vars)
    })

    output$alerte_noms <- shiny::renderUI({
      noms <- trimws(choix_noms())
      pb <- character(0)
      if (any(duplicated(noms))) pb <- c(pb, paste("Noms en double :", paste(unique(noms[duplicated(noms)]), collapse = ", ")))
      if (any(make.names(noms) != noms)) pb <- c(pb, "Certains noms contiennent des espaces ou des caractères spéciaux : ils devront être écrits entre `backticks` dans le code.")
      if (length(pb) == 0) return(NULL)
      shiny::div(style = "color:#b30000;", lapply(pb, shiny::p))
    })

    code <- shiny::reactive({
      m <- metas()
      BaseR_code(
        data_name = nom_base(),
        vars = input$vars,
        formats = choix_formats(),
        classes = vapply(m, `[[`, "", "classe"),
        labelled = vapply(m, `[[`, FALSE, "labelled"),
        new_names = choix_noms(),
        sortie = input$sortie,
        poids = input$poids,
        strates = input$strates,
        out_name = input$out_name,
        design_name = input$design_name
      )
    })

    # code complet : packages, import, base de travail
    code_complet <- function(valide) {
      imp <- code_import_r()
      corps <- c(
        if (nzchar(imp)) c("## Import des données", imp, ""),
        if (valide) code()
      )
      if (length(corps) == 0) return(code_packages(pkgs_sel()))
      fusionner_code(paste(corps, collapse = "\n"), pkgs_sel())
    }

    output$code <- shiny::renderText({
      if (length(input$vars) > 0) code_complet(TRUE) else fusionner_code(paste(c(
        if (nzchar(code_import_r())) c("## Import des données", code_import_r(), ""),
        "# Sélectionnez au moins une variable (onglet 1)."
      ), collapse = "\n"), pkgs_sel())
    })

    shiny::observeEvent(input$done, {
      valide <- length(input$vars) > 0
      charger_packages(pkgs_sel())
      txt <- code_complet(valide)
      if (nzchar(txt)) inserer_code(txt)
      if (isTRUE(input$executer) && (valide || depuis_fichier())) {
        if (valide && !"package:dplyr" %in% search()) {
          message("Le code a été inséré mais pas exécuté : chargez d'abord le tidyverse (library(tidyverse)), ou cochez-le dans l'onglet 0. Démarrage.")
        } else {
          executer_code(txt)
        }
      }
      shiny::stopApp(invisible(txt))
    })

    shiny::observeEvent(input$cancel, shiny::stopApp(invisible(NULL)))
  }

  viewer <- if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    shiny::dialogViewer("BaseR", width = 1100, height = 800)
  } else {
    shiny::browserViewer()
  }
  shiny::runGadget(ui, server, viewer = viewer, stopOnCancel = FALSE)
}

#' Version « Addins » de BaseR() (menu Addins de RStudio)
#' @export
BaseR_addin <- function() {
  BaseR(executer = TRUE)
}
