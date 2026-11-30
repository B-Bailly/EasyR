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
#'   l'interface propose les bases présentes dans l'environnement.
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
  if (is.null(data_name_init) && length(bases_dispo()) == 0) {
    stop("Aucune base de données (data frame) dans l'environnement. Chargez d'abord vos données.")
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
      # --- Onglet 1 : sélection
      miniUI::miniTabPanel(
        "1. Variables", icon = shiny::icon("magnifying-glass"),
        miniUI::miniContentPanel(
          if (is.null(data_name_init)) {
            shiny::selectInput("data_name", "Base de données de départ", choices = bases_dispo())
          },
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
          shiny::checkboxInput("executer", "Créer aussi les objets dans l'environnement en fermant la fenêtre", value = executer)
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

    # La base de départ (on ne la copie pas : on y accède seulement)
    nom_base <- shiny::reactive({
      if (!is.null(data_name_init)) data_name_init else shiny::req(input$data_name)
    })
    base <- shiny::reactive({
      if (!is.null(data)) data else get(nom_base(), envir = .GlobalEnv)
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
      cle_base <- nom_base()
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

    output$code <- shiny::renderText(code())

    shiny::observeEvent(input$done, {
      txt <- code()
      if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
        rstudioapi::insertText(paste0(txt, "\n"))
      } else {
        cat(txt, "\n")
      }
      if (isTRUE(input$executer) && length(input$vars) > 0) {
        if (!"package:dplyr" %in% search()) {
          message("Le code a été inséré mais pas exécuté : chargez d'abord le tidyverse (library(tidyverse)).")
        } else {
          tryCatch(
            eval(parse(text = txt), envir = .GlobalEnv),
            error = function(e) message("Le code a été inséré, mais son exécution a échoué : ", conditionMessage(e))
          )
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
