# ---------------------------------------------------------------------------
# GeomR.R : analyses factorielles en clic-bouton
# ---------------------------------------------------------------------------

TEXTE_METHODES <- paste(
  "ACM : plusieurs variables qualitatives (par exemple les genres de films aimés). C'est la méthode la plus utilisée sur PCF 2018.",
  "ACM spécifique : une ACM dans laquelle certaines modalités (NSP, refus, modalités très rares) sont exclues du calcul des axes, sans supprimer les individus (Le Roux et Rouanet ; package GDAtools).",
  "AFC : un tableau croisé entre deux variables qualitatives qui ont chacune assez de modalités (par exemple PCS × fréquence de jeu).",
  "ACP : plusieurs variables quantitatives (nombre de livres, de genres musicaux...).",
  sep = "\n\n"
)

TEXTE_CR <- paste(
  "Centrer : retirer la moyenne de chaque variable (toujours fait en ACP).",
  "Réduire (normaliser) : diviser chaque variable par son écart-type, pour qu'elles aient toutes une variance de 1.",
  "À cocher quand les variables n'ont pas la même unité ou pas la même dispersion (âge en années et nombre de livres, par exemple) : sinon, la variable la plus dispersée écrase les autres.",
  "Ne s'applique qu'à l'ACP : en AFC et en ACM, on travaille sur des effectifs, qu'on ne centre-réduit pas.",
  sep = "\n\n"
)

#' Analyses factorielles (ACM, ACM spécifique, AFC, ACP) en « clic-bouton »
#'
#' Ouvre une interface pour choisir la méthode, les variables actives et
#' supplémentaires, les modalités à exclure (ACM spécifique), et le
#' centrage-réduction (ACP). Les pondérations sont prises en compte
#' automatiquement si l'objet est un design (survey ou srvyr), ou via une
#' variable de pondération pour une base de données.
#'
#' @param objet une base de données ou un design pondéré
#' @param executer si TRUE, le code est aussi exécuté à la fermeture
#' @return le code généré, de manière invisible
#' @export
GeomR <- function(objet = NULL, executer = FALSE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  pk <- packages_fonction("GeomR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(".petit { color:#666; font-size:0.85em; } pre { white-space: pre-wrap; }"))),
    miniUI::gadgetTitleBar(
      "Analyse factorielle",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      miniUI::miniTabPanel(
        "1. Méthode", icon = shiny::icon("compass"),
        miniUI::miniContentPanel(
          if (is.null(nom_init)) shiny::selectInput("objet_name", "Base de données ou design", choices = objets_dispo()),
          shiny::uiOutput("type_objet"),
          shiny::radioButtons(
            "methode", shiny::tagList("Méthode", aide(TEXTE_METHODES)),
            choices = c(
              "Analyse des correspondances multiples (ACM)" = "acm",
              "ACM spécifique (exclure des modalités du calcul)" = "acmspe",
              "Analyse factorielle des correspondances (AFC)" = "afc",
              "Analyse en composantes principales (ACP)" = "acp"
            )
          ),
          shiny::uiOutput("ui_poids"),
          shiny::textInput("nom", "Nom du résultat", value = "acm")
        )
      ),
      miniUI::miniTabPanel(
        "2. Variables", icon = shiny::icon("table-columns"),
        miniUI::miniContentPanel(
          shiny::conditionalPanel(
            "input.methode != 'afc'",
            shiny::selectizeInput("actives", shiny::tagList("Variables actives", aide("Les variables qui servent à construire les axes. En ACM : des variables qui décrivent un même domaine de pratiques ou de goûts. En ACP : des variables quantitatives.")),
                                  choices = NULL, multiple = TRUE, width = "100%",
                                  options = list(placeholder = "Rechercher...", plugins = list("remove_button"))),
            shiny::selectizeInput("sups", shiny::tagList("Variables supplémentaires (qualitatives)", aide("Projetées sur les axes après leur calcul, sans y contribuer : typiquement les propriétés sociales (sexe, âge, PCS, diplôme), pour interpréter sociologiquement l'espace.")),
                                  choices = NULL, multiple = TRUE, width = "100%",
                                  options = list(placeholder = "Rechercher...", plugins = list("remove_button")))
          ),
          shiny::conditionalPanel(
            "input.methode == 'acmspe'",
            shiny::selectizeInput("excl", shiny::tagList("Modalités exclues du calcul", aide("Typiquement : NSP, refus, ou modalités très rares (moins de 5 %). Les individus qui les ont choisies restent dans l'analyse.")),
                                  choices = NULL, multiple = TRUE, width = "100%",
                                  options = list(plugins = list("remove_button")))
          ),
          shiny::conditionalPanel(
            "input.methode == 'acp'",
            shiny::checkboxInput("cr", shiny::tagList("Centrer et réduire (normaliser) les variables", aide(TEXTE_CR)), value = TRUE)
          ),
          shiny::conditionalPanel(
            "input.methode == 'afc'",
            shiny::selectizeInput("ligne", "Variable en ligne", choices = NULL, width = "100%"),
            shiny::selectizeInput("colonne", "Variable en colonne", choices = NULL, width = "100%"),
            shiny::p("L'AFC analyse le tableau croisé des deux variables : elle a de l'intérêt quand chacune a assez de modalités (au moins 3 ou 4).", class = "petit")
          ),
          shiny::uiOutput("alertes"),
          shiny::tableOutput("rares")
        )
      ),
      miniUI::miniTabPanel(
        "3. Résultats", icon = shiny::icon("chart-simple"),
        miniUI::miniContentPanel(
          shiny::actionButton("calculer", "Calculer", icon = shiny::icon("play"), class = "btn-primary"),
          shiny::p("Le calcul n'est lancé que lorsque vous cliquez. L'exploration détaillée se fait ensuite avec explor(), dans la console.", class = "petit"),
          shiny::uiOutput("message"),
          shiny::h5("Valeurs propres (inertie de chaque axe)"),
          shiny::tableOutput("valeurs_propres"),
          shiny::plotOutput("plan", height = "450px")
        )
      ),
      miniUI::miniTabPanel(
        "4. Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::p("Voici le code. En cliquant sur ", shiny::strong("Terminé"), ", il sera inséré dans votre script."),
          shiny::checkboxInput("executer", "Exécuter aussi le code en fermant la fenêtre", value = executer),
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
      shiny::p(shiny::icon("circle-check"), sprintf("%s est %s%s", nom_objet(), libelle_source(type()),
        if (type() != "df") " : les pondérations du design seront utilisées." else "."), class = "petit")
    })
    output$ui_poids <- shiny::renderUI({
      if (type() != "df") return(NULL)
      num <- names(df())[vapply(df(), is.numeric, logical(1))]
      shiny::selectInput("poids", shiny::tagList("Variable de pondération (facultatif)", aide("Dans PCF 2018 : pond. Elle est passée à l'argument row.w (poids des lignes).")),
                         choices = c("(aucune)" = "", num), selected = if ("pond" %in% num) "pond" else "")
    })
    shiny::observeEvent(input$methode, {
      shiny::updateTextInput(session, "nom", value = switch(input$methode, acm = "acm", acmspe = "acm_spe", afc = "afc", acp = "acp"))
    })

    shiny::observe({
      d <- df()
      categ <- names(d)[vapply(d, est_categorielle, logical(1))]
      num <- names(d)[vapply(d, function(x) is.numeric(x) && is.null(attr(x, "labels", exact = TRUE)), logical(1))]
      act <- if (input$methode == "acp") num else categ
      shiny::updateSelectizeInput(session, "actives", choices = choix_variables(d, act),
                                  selected = intersect(shiny::isolate(input$actives), act), server = TRUE)
      shiny::updateSelectizeInput(session, "sups", choices = choix_variables(d, categ),
                                  selected = intersect(shiny::isolate(input$sups), categ), server = TRUE)
      shiny::updateSelectizeInput(session, "ligne", choices = c("", choix_variables(d, categ)), server = TRUE)
      shiny::updateSelectizeInput(session, "colonne", choices = c("", choix_variables(d, categ)), server = TRUE)
    })

    # modalités des variables actives, pour l'ACM spécifique (format variable.modalité)
    shiny::observe({
      acts <- input$actives
      d <- df()
      mods <- unlist(lapply(acts, function(v) paste(v, modalites(d[[v]]), sep = ".")))
      shiny::updateSelectizeInput(session, "excl", choices = mods, selected = intersect(shiny::isolate(input$excl), mods))
    })

    # --- modalités rares (moins de 5 %) parmi les variables actives d'une ACM
    output$rares <- shiny::renderTable({
      if (!input$methode %in% c("acm", "acmspe") || length(input$actives) == 0) return(NULL)
      d <- df()
      lignes <- lapply(input$actives, function(v) {
        x <- d[[v]]
        if (!is.null(attr(x, "labels", exact = TRUE))) x <- labelled::to_factor(x)
        p <- prop.table(table(x)) * 100
        p <- p[p < 5]
        if (length(p) == 0) return(NULL)
        data.frame(Variable = v, Modalité = names(p), `%` = round(as.numeric(p), 1), check.names = FALSE)
      })
      res <- do.call(rbind, lignes)
      if (is.null(res)) return(NULL)
      res
    }, caption = "Modalités actives rares (moins de 5 %) : à regrouper, à passer en supplémentaire, ou à exclure avec une ACM spécifique.",
       caption.placement = "top", spacing = "xs")

    output$alertes <- shiny::renderUI({
      m <- input$methode
      msg <- character(0)
      if (m %in% c("acm", "acmspe", "acp") && length(input$actives) > 0 && length(input$actives) < 3) {
        msg <- c(msg, "Avec moins de 3 variables actives, une analyse factorielle a peu d'intérêt : un tableau croisé suffit.")
      }
      if (length(intersect(input$actives, input$sups)) > 0) {
        msg <- c(msg, "Une variable ne peut pas être à la fois active et supplémentaire.")
      }
      if (m == "afc" && nzchar(input$ligne) && identical(input$ligne, input$colonne)) {
        msg <- c(msg, "Choisissez deux variables différentes.")
      }
      if (length(msg) == 0) return(NULL)
      shiny::div(style = "color:#b30000;", lapply(msg, shiny::p))
    })

    sections <- shiny::reactive({
      m <- input$methode
      d <- df()
      if (m == "afc") {
        if (is.null(input$ligne) || !nzchar(input$ligne) || is.null(input$colonne) || !nzchar(input$colonne)) return(NULL)
        vars <- c(input$ligne, input$colonne)
      } else {
        if (length(input$actives) == 0) return(NULL)
        vars <- c(input$actives, input$sups)
      }
      lab <- any(vapply(d[vars], function(x) !is.null(attr(x, "labels", exact = TRUE)), logical(1)))
      geom_code(
        objet_name = nom_objet(), type = type(), methode = m,
        actives = input$actives, sups = setdiff(input$sups, input$actives),
        ligne = input$ligne, colonne = input$colonne,
        poids = if (type() == "df") input$poids else NULL,
        excl = input$excl, centrer_reduire = isTRUE(input$cr),
        labelled_present = lab, nom = if (nzchar(input$nom)) input$nom else "res"
      )
    })

    output$code <- shiny::renderText({
      s <- sections()
      if (is.null(s)) return(fusionner_code("# Choisissez les variables (onglet 2).", pkgs_sel()))
      fusionner_code(geom_code_texte(s), pkgs_sel())
    })

    resultat <- shiny::eventReactive(input$calculer, {
      s <- sections()
      shiny::validate(shiny::need(!is.null(s), "Choisissez d'abord les variables (onglet 2)."))
      e <- new.env(parent = .GlobalEnv)
      assign(nom_objet(), obj(), envir = e)
      res <- list(erreur = NULL)
      shiny::withProgress(message = "Calcul en cours...", {
        tryCatch({
          eval(parse(text = paste(c(s$packages, s$preparation, s$calcul), collapse = "\n")), envir = e)
          r <- get(if (nzchar(input$nom)) input$nom else "res", envir = e)
          eig <- r$eig
          eig <- if (is.list(eig) && !is.data.frame(eig)) {
            as.data.frame(lapply(eig, function(z) utils::head(z, 10))) # speMCA : une liste
          } else {
            as.data.frame(utils::head(eig, 10)) # FactoMineR : une matrice à 3 colonnes
          }
          res$eig <- data.frame(Axe = seq_len(nrow(eig)), round(eig, 2), check.names = FALSE)
          if (ncol(res$eig) == 4) names(res$eig)[2:4] <- c("Valeur propre", "% d'inertie", "% cumulé")
          res$plan <- switch(input$methode,
            acm = if (requireNamespace("factoextra", quietly = TRUE)) factoextra::fviz_mca_var(r, repel = TRUE) else NULL,
            acmspe = GDAtools::ggcloud_variables(r, shapes = FALSE),
            afc = if (requireNamespace("factoextra", quietly = TRUE)) factoextra::fviz_ca_biplot(r, repel = TRUE) else NULL,
            acp = if (requireNamespace("factoextra", quietly = TRUE)) factoextra::fviz_pca_var(r, repel = TRUE) else NULL
          )
        }, error = function(err) res$erreur <<- conditionMessage(err))
      })
      res
    })

    output$message <- shiny::renderUI({
      r <- resultat()
      if (!is.null(r$erreur)) shiny::p(shiny::icon("triangle-exclamation"), "Erreur : ", r$erreur, style = "color:#b30000;")
    })
    output$valeurs_propres <- shiny::renderTable(resultat()$eig, spacing = "xs")
    output$plan <- shiny::renderPlot({
      p <- resultat()$plan
      if (!is.null(p)) print(p)
    })

    shiny::observeEvent(input$done, {
      brut <- { s <- sections(); if (is.null(s)) "" else geom_code_texte(s) }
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

  shiny::runGadget(ui, server, viewer = viewer_pcf("GeomR"), stopOnCancel = FALSE)
}

#' Version « Addins » de GeomR()
#' @export
GeomR_addin <- function() GeomR()
