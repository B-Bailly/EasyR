# ---------------------------------------------------------------------------
# RegR.R : régressions linéaire et logistique en clic-bouton
# ---------------------------------------------------------------------------

TEXTE_FAMILLE <- paste(
  "La famille de régression est choisie automatiquement d'après la variable à expliquer :",
  "- variable continue (numérique, plus de 2 valeurs) : régression linéaire. Les coefficients s'interprètent en unités de la variable (par exemple, en nombre de livres).",
  "- variable à 2 modalités : régression logistique. Les résultats sont des odds ratios (OR) : OR > 1, effet positif ; OR < 1, effet négatif.",
  "- autre cas : recodez d'abord la variable (avec RecodeR) en 2 modalités, ou choisissez une variable continue.",
  sep = "\n"
)

#' Régression linéaire ou logistique en « clic-bouton »
#'
#' Ouvre une interface pour choisir la variable à expliquer, les variables
#' explicatives et leurs modalités de référence, estimer le modèle et
#' visualiser les résultats. Le type de régression est choisi
#' automatiquement (linéaire pour une variable continue, logistique pour une
#' variable à deux modalités), de même que les fonctions (lm/glm pour une base
#' de données, svyglm pour un design pondéré). Le code reprend les fonctions
#' du cours : tbl_regression(), ggcoef_model(), vif(), step() ou
#' step_with_na().
#'
#' @param objet une base de données ou un design pondéré (survey ou srvyr)
#' @param executer si TRUE, le code est aussi exécuté à la fermeture
#' @return le code généré, de manière invisible
#' @export
RegR <- function(objet = NULL, executer = FALSE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  pk <- packages_fonction("RegR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(".petit { color:#666; font-size:0.85em; } pre { white-space: pre-wrap; }"))),
    miniUI::gadgetTitleBar(
      "Régression",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      miniUI::miniTabPanel(
        "1. Modèle", icon = shiny::icon("sliders"),
        miniUI::miniContentPanel(
          if (is.null(nom_init)) shiny::selectInput("objet_name", "Base de données ou design", choices = objets_dispo()),
          shiny::uiOutput("type_objet"),
          shiny::selectizeInput("y", shiny::tagList("Variable à expliquer", aide(TEXTE_FAMILLE)),
                                choices = NULL, width = "100%",
                                options = list(placeholder = "Rechercher...")),
          shiny::uiOutput("ui_y"),
          shiny::selectizeInput("xs", shiny::tagList("Variables explicatives", aide("Choisissez-les à partir d'hypothèses sociologiques et d'analyses bivariées préalables. Évitez de mettre plusieurs variables qui mesurent la même chose (diplôme du père et de la mère, PCS et revenu...) : c'est le problème de la multicolinéarité.")),
                                choices = NULL, multiple = TRUE, width = "100%",
                                options = list(placeholder = "Rechercher...", plugins = list("remove_button"))),
          shiny::uiOutput("ui_poids"),
          shiny::textInput("mod_name", "Nom du modèle", value = "mod")
        )
      ),
      miniUI::miniTabPanel(
        "2. Références", icon = shiny::icon("anchor"),
        miniUI::miniContentPanel(
          shiny::h5("Traitement des variables explicatives", aide("Chaque modalité d'une variable catégorielle est comparée à la modalité de référence : « toutes choses égales par ailleurs, être une femme plutôt qu'un homme... ». Choisissez une référence nombreuse et facile à interpréter (par exemple les ménages ouvriers, ou le diplôme le plus faible).")),
          shiny::uiOutput("ui_refs")
        )
      ),
      miniUI::miniTabPanel(
        "3. Options", icon = shiny::icon("gear"),
        miniUI::miniContentPanel(
          shiny::checkboxInput("opt_bivarie", shiny::tagList("Analyse bivariée préalable", aide("Croise chaque variable explicative avec la variable à expliquer : ce sont les effets bruts, à comparer aux effets nets de la régression.")), TRUE),
          shiny::checkboxInput("opt_graphique", shiny::tagList("Graphique des coefficients (ggcoef_model)", aide("Chaque point est un coefficient (ou un odds ratio), chaque segment son intervalle de confiance. Un segment qui traverse la ligne verticale correspond à un effet non significatif.")), TRUE),
          shiny::checkboxInput("opt_vif", shiny::tagList("Contrôle de la multicolinéarité (vif)", aide("Vérifie qu'aucune variable explicative n'est presque une combinaison des autres.")), TRUE),
          shiny::checkboxInput("opt_step", shiny::tagList("Réduction du modèle (step)", aide("Retire une à une les variables qui n'améliorent pas le modèle, selon l'AIC. Ne remplace pas le raisonnement sur le choix des variables. Peut être long avec beaucoup de variables.")), FALSE),
          shiny::checkboxInput("executer", "Exécuter aussi le code en fermant la fenêtre", value = executer)
        )
      ),
      miniUI::miniTabPanel(
        "4. Résultats", icon = shiny::icon("table"),
        miniUI::miniContentPanel(
          shiny::actionButton("estimer", "Estimer le modèle", icon = shiny::icon("play"), class = "btn-primary"),
          shiny::p("Le modèle n'est estimé que lorsque vous cliquez, pour rester rapide sur les ordinateurs peu puissants.", class = "petit"),
          shiny::uiOutput("message"),
          shiny::tableOutput("resultats"),
          shiny::plotOutput("graphique", height = "400px"),
          shiny::verbatimTextOutput("vif")
        )
      ),
      miniUI::miniTabPanel(
        "5. Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::p("Voici le code. En cliquant sur ", shiny::strong("Terminé"), ", il sera inséré dans votre script."),
          shiny::verbatimTextOutput("code")
        )
      )
    )
  )

  server <- function(input, output, session) {

    # packages cochés dans l'onglet 0. Packages
    pkgs_sel <- shiny::reactive(packages_choisis(input, pk))

    nom_objet <- shiny::reactive(if (!is.null(nom_init)) nom_init else shiny::req(input$objet_name))
    obj <- shiny::reactive(if (!is.null(objet)) objet else get(nom_objet(), envir = .GlobalEnv))
    type <- shiny::reactive(type_source(obj()))
    df <- shiny::reactive(donnees_source(obj()))

    output$type_objet <- shiny::renderUI({
      txt <- if (type() == "df") {
        "base de données : lm() ou glm() ; vous pouvez indiquer une variable de pondération."
      } else {
        "design pondéré : svyglm(), qui tient compte des pondérations dans les coefficients et les intervalles de confiance."
      }
      shiny::p(shiny::icon("circle-check"), paste0(nom_objet(), " est une ", txt), class = "petit")
    })

    shiny::observe({
      d <- df()
      ch <- choix_variables(d)
      shiny::updateSelectizeInput(session, "y", choices = c("", ch), server = TRUE)
      shiny::updateSelectizeInput(session, "xs", choices = ch, server = TRUE)
    })

    # --- la variable à expliquer et la famille de régression
    famille <- shiny::reactive({
      y <- input$y
      if (is.null(y) || !nzchar(y)) return(NA)
      x <- df()[[y]]
      n <- length(unique(x[!is.na(x)]))
      if (n == 2) "logistique" else if (is.numeric(x) && is.null(attr(x, "labels", exact = TRUE)) && n > 2) "lineaire" else NA
    })

    output$ui_y <- shiny::renderUI({
      y <- input$y
      if (is.null(y) || !nzchar(y)) return(NULL)
      f <- famille()
      if (is.na(f)) {
        return(shiny::p(shiny::icon("triangle-exclamation"),
                        "Cette variable n'est ni continue ni à deux modalités : recodez-la d'abord (par exemple avec RecodeR()).",
                        style = "color:#b30000;"))
      }
      if (f == "lineaire") {
        return(shiny::p(shiny::icon("chart-line"), "Variable continue : régression linéaire.", class = "petit"))
      }
      mods <- modalites(df()[[y]])
      shiny::tagList(
        shiny::p(shiny::icon("code-branch"), "Variable à deux modalités : régression logistique.", class = "petit"),
        shiny::selectInput("y_event", shiny::tagList("Modalité étudiée", aide("La régression modélise la probabilité de cette modalité (par exemple « Oui », avoir pratiqué). L'autre modalité sert de référence.")),
                           choices = mods, selected = shiny::isolate(if (!is.null(input$y_event) && input$y_event %in% mods) input$y_event else mods[length(mods)]))
      )
    })

    output$ui_poids <- shiny::renderUI({
      if (type() != "df") return(NULL)
      num <- names(df())[vapply(df(), is.numeric, logical(1))]
      shiny::selectInput("poids", shiny::tagList("Variable de pondération (facultatif)", aide("Sur une base de données, la pondération corrige les coefficients ; pour des intervalles de confiance exacts sur données pondérées, créez plutôt un design (avec BaseR) et relancez RegR sur le design.")),
                         choices = c("(aucune)" = "", num), selected = if ("pond" %in% num) "pond" else "")
    })

    # --- références des variables explicatives
    id_x <- function(prefixe, v) paste0(prefixe, "_", match(v, names(df())))
    output$ui_refs <- shiny::renderUI({
      xs <- input$xs
      if (length(xs) == 0) return(shiny::p("Choisissez d'abord des variables explicatives (onglet 1)."))
      lapply(xs, function(v) {
        x <- df()[[v]]
        cat_def <- est_categorielle(x)
        id_cat <- id_x("cat", v)
        est_cat <- shiny::isolate(if (is.null(input[[id_cat]])) cat_def else input[[id_cat]])
        mods <- modalites(x)
        shiny::fluidRow(
          style = "border-bottom:1px solid #eee; padding-top:6px;",
          shiny::column(4, shiny::strong(v), shiny::br(), shiny::span(var_label_or_empty(x), class = "petit")),
          shiny::column(3, shiny::checkboxInput(id_cat, "Catégorielle", value = est_cat)),
          shiny::column(5, shiny::conditionalPanel(
            sprintf("input['%s']", id_cat),
            if (length(mods) <= 60) shiny::selectInput(id_x("ref", v), "Référence", choices = mods,
                                    selected = shiny::isolate(input[[id_x("ref", v)]])) else shiny::p("Trop de modalités : traitez-la comme continue ou recodez-la.", class = "petit")
          ))
        )
      })
    })

    params <- shiny::reactive({
      y <- input$y
      xs <- input$xs
      f <- famille()
      if (is.null(y) || !nzchar(y) || length(xs) == 0 || is.na(f)) return(NULL)
      d <- df()
      cat_x <- stats::setNames(vapply(xs, function(v) {
        cc <- input[[id_x("cat", v)]]
        if (is.null(cc)) est_categorielle(d[[v]]) else isTRUE(cc)
      }, logical(1)), xs)
      refs <- stats::setNames(vapply(xs, function(v) {
        r <- input[[id_x("ref", v)]]
        if (is.null(r)) modalites(d[[v]])[1] else r
      }, character(1)), xs)
      depart <- stats::setNames(vapply(c(y, xs), function(v) {
        x <- d[[v]]
        if (!is.null(attr(x, "labels", exact = TRUE))) "labelled" else if (is.factor(x)) "factor" else "autre"
      }, character(1)), c(y, xs))
      y_ref <- NULL
      if (f == "logistique") {
        mods <- modalites(d[[y]])
        ev <- if (is.null(input$y_event)) mods[length(mods)] else input$y_event
        y_ref <- setdiff(mods, ev)[1]
      }
      list(
        objet_name = nom_objet(), type = type(), y = y, xs = xs, famille = f,
        y_ref = y_ref, cat_x = cat_x, refs = refs, depart = depart,
        poids = if (type() == "df") input$poids else NULL,
        na_presents = anyNA(d[c(y, xs)]),
        options = c(bivarie = isTRUE(input$opt_bivarie), vif = isTRUE(input$opt_vif),
                    step = isTRUE(input$opt_step), graphique = isTRUE(input$opt_graphique)),
        mod_name = if (nzchar(input$mod_name)) input$mod_name else "mod"
      )
    })

    sections <- shiny::reactive({
      p <- params()
      if (is.null(p)) return(NULL)
      do.call(regr_code, p)
    })

    output$code <- shiny::renderText({
      s <- sections()
      if (is.null(s)) return(fusionner_code("# Choisissez la variable à expliquer et au moins une variable explicative.", pkgs_sel()))
      fusionner_code(regr_code_texte(s), pkgs_sel())
    })

    # --- estimation, seulement au clic ; dans un environnement séparé, pour ne pas
    #     modifier les objets de l'utilisateur
    resultat <- shiny::eventReactive(input$estimer, {
      s <- sections()
      p <- params()
      shiny::validate(shiny::need(!is.null(s), "Choisissez la variable à expliquer et au moins une variable explicative."))
      e <- new.env(parent = .GlobalEnv)
      assign(p$objet_name, obj(), envir = e)
      a_executer <- c(s$packages, s$preparation, s$modele)
      res <- list(erreur = NULL)
      shiny::withProgress(message = "Estimation du modèle...", {
        tryCatch({
          eval(parse(text = paste(a_executer, collapse = "\n")), envir = e)
          mod <- get(p$mod_name, envir = e)
          res$tableau <- tibble::as_tibble(
            gtsummary::tbl_regression(mod, exponentiate = p$famille == "logistique", intercept = p$famille == "lineaire"),
            col_labels = TRUE
          )
          if (isTRUE(p$options[["graphique"]])) res$graphique <- ggstats::ggcoef_model(mod, exponentiate = p$famille == "logistique")
          if (isTRUE(p$options[["vif"]]) && length(p$xs) > 1 && requireNamespace("car", quietly = TRUE)) res$vif <- car::vif(mod)
        }, error = function(err) res$erreur <<- conditionMessage(err))
      })
      res
    })

    output$message <- shiny::renderUI({
      r <- resultat()
      if (!is.null(r$erreur)) shiny::p(shiny::icon("triangle-exclamation"), "Erreur : ", r$erreur, style = "color:#b30000;")
    })
    output$resultats <- shiny::renderTable(resultat()$tableau, na = "")
    output$graphique <- shiny::renderPlot({
      g <- resultat()$graphique
      if (!is.null(g)) print(g)
    })
    output$vif <- shiny::renderPrint({
      v <- resultat()$vif
      if (!is.null(v)) {
        cat("Multicolinéarité (lire la dernière colonne ; problème au-delà de 2,2 environ) :\n")
        print(v)
      }
    })

    shiny::observeEvent(input$done, {
      brut <- { s <- sections(); if (is.null(s)) "" else regr_code_texte(s) }
      valide <- nzchar(brut)
      pk_sel <- pkgs_sel()
      charger_packages(pk_sel)
      # code complet ; si rien n'a été choisi, seulement le chargement des packages
      txt <- if (valide) fusionner_code(brut, pk_sel) else code_packages(pk_sel)
      if (nzchar(txt)) inserer_code(txt)
      if (valide && isTRUE(input$executer)) executer_code(txt)
      shiny::stopApp(invisible(txt))
    })
    shiny::observeEvent(input$cancel, shiny::stopApp(invisible(NULL)))
  }

  shiny::runGadget(ui, server, viewer = viewer_pcf("RegR"), stopOnCancel = FALSE)
}

#' Version « Addins » de RegR()
#' @export
RegR_addin <- function() RegR()
