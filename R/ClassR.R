# ---------------------------------------------------------------------------
# ClassR.R : classification ascendante hiérarchique (CAH) en clic-bouton
# ---------------------------------------------------------------------------

TEXTE_BASE_CAH <- paste(
  "La CAH mesure des distances entre individus à partir de variables quantitatives.",
  "Coordonnées d'une ACM (comme dans le cours) : on fait d'abord une ACM sur les variables qualitatives d'intérêt, puis la CAH sur les coordonnées des individus sur les premiers axes.",
  "Variables quantitatives : quand on dispose directement de suffisamment de variables quantitatives d'intérêt.",
  sep = "\n\n"
)

#' Classification ascendante hiérarchique en « clic-bouton »
#'
#' Reprend la démarche du cours : ACM préparatoire (ou variables quantitatives),
#' matrice des distances sur les premiers axes, CAH de Ward, dendrogramme,
#' perte d'inertie, découpage en classes, classes sur le plan de l'ACM et
#' tableau de description des classes. Fonctionne sur une base de données ou
#' un design pondéré.
#'
#' @param objet une base de données ou un design pondéré
#' @param executer si TRUE, le code est aussi exécuté à la fermeture
#' @return le code généré, de manière invisible
#' @export
ClassR <- function(objet = NULL, executer = FALSE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  pk <- packages_fonction("ClassR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(".petit { color:#666; font-size:0.85em; } pre { white-space: pre-wrap; }"))),
    miniUI::gadgetTitleBar(
      "ClassR : classification ascendante hiérarchique",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      miniUI::miniTabPanel(
        "1. Données", icon = shiny::icon("database"),
        miniUI::miniContentPanel(
          if (is.null(nom_init)) shiny::selectInput("objet_name", "Base de données ou design", choices = objets_dispo()),
          shiny::uiOutput("type_objet"),
          shiny::radioButtons("base", shiny::tagList("Classer à partir de", aide(TEXTE_BASE_CAH)),
                              choices = c("Coordonnées d'une ACM (comme dans le cours)" = "acm", "Variables quantitatives" = "quanti")),
          shiny::selectizeInput("actives", shiny::tagList("Variables actives", aide("ACM : les variables qualitatives qui décrivent le domaine étudié (par exemple les genres de livres lus). Variables quantitatives : celles sur lesquelles on calcule les distances.")),
                                choices = NULL, multiple = TRUE, width = "100%",
                                options = list(plugins = list("remove_button"), placeholder = "Rechercher...")),
          shiny::selectizeInput("sups", shiny::tagList("Variables supplémentaires", aide("Elles ne servent pas à construire les classes, mais à les décrire dans le tableau final (sexe, âge, PCS...). Dans l'ACM, ce sont des variables supplémentaires.")),
                                choices = NULL, multiple = TRUE, width = "100%",
                                options = list(plugins = list("remove_button"), placeholder = "Rechercher...")),
          shiny::conditionalPanel("input.base == 'quanti'",
            shiny::checkboxInput("cr", shiny::tagList("Centrer et réduire les variables", aide("Recommandé quand les variables n'ont pas la même unité : sinon, la plus dispersée détermine à elle seule les distances.")), TRUE)),
          shiny::uiOutput("ui_poids"),
          shiny::uiOutput("taille")
        )
      ),
      miniUI::miniTabPanel(
        "2. Arbre", icon = shiny::icon("sitemap"),
        miniUI::miniContentPanel(
          shiny::conditionalPanel("input.base == 'acm'",
            shiny::numericInput("n_axes", shiny::tagList("Nombre d'axes de l'ACM utilisés", aide("Le cours utilise les 2 premiers axes. Avec plus d'axes, la classification tient compte d'oppositions secondaires. Retenez les axes que vous savez interpréter.")), 2, min = 1, max = 10)),
          shiny::actionButton("calculer", "Calculer la CAH", icon = shiny::icon("play"), class = "btn-primary"),
          shiny::uiOutput("message"),
          shiny::fluidRow(
            shiny::column(6, shiny::plotOutput("dendro", height = "380px")),
            shiny::column(6, shiny::plotOutput("inertie", height = "380px"))
          ),
          shiny::p("En général, on coupe l'arbre juste avant une forte perte d'inertie. Ce n'est qu'un indicateur : on retient le nombre de classes qui donne une typologie interprétable.", class = "petit")
        )
      ),
      miniUI::miniTabPanel(
        "3. Classes", icon = shiny::icon("object-group"),
        miniUI::miniContentPanel(
          shiny::sliderInput("k", "Nombre de classes", min = 2, max = 10, value = 3, step = 1),
          shiny::fluidRow(
            shiny::column(6, shiny::plotOutput("dendro_k", height = "350px")),
            shiny::column(6, shiny::plotOutput("plan", height = "350px"))
          ),
          shiny::tableOutput("effectifs"),
          shiny::actionButton("decrire", "Décrire les classes (tableau)", icon = shiny::icon("table")),
          shiny::uiOutput("tableau")
        )
      ),
      miniUI::miniTabPanel(
        "4. Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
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
      shiny::selectInput("poids", "Variable de pondération (facultatif)", choices = c("(aucune)" = "", num),
                         selected = if ("pond" %in% num) "pond" else "")
    })

    shiny::observe({
      d <- df()
      categ <- names(d)[vapply(d, est_categorielle, logical(1))]
      num <- names(d)[vapply(d, function(x) is.numeric(x) && is.null(attr(x, "labels", exact = TRUE)), logical(1))]
      act <- if (input$base == "acm") categ else num
      shiny::updateSelectizeInput(session, "actives", choices = choix_variables(d, act),
                                  selected = intersect(shiny::isolate(input$actives), act), server = TRUE)
      shiny::updateSelectizeInput(session, "sups", choices = choix_variables(d),
                                  selected = shiny::isolate(input$sups), server = TRUE)
    })

    # --- avertissement sur la mémoire : n(n-1)/2 distances de 8 octets
    output$taille <- shiny::renderUI({
      vars <- c(input$actives, input$sups)
      if (length(vars) == 0) return(NULL)
      n <- sum(stats::complete.cases(df()[vars]))
      mo <- n * (n - 1) / 2 * 8 / 1024^2
      txt <- sprintf("%s individus sans valeur manquante : la matrice des distances occupera environ %s Mo de mémoire.",
                     format(n, big.mark = " "), format(round(mo), big.mark = " "))
      if (mo > 1500) {
        shiny::p(shiny::icon("triangle-exclamation"), txt, " C'est beaucoup pour un ordinateur ordinaire : filtrez la population étudiée, ou travaillez sur un échantillon.", style = "color:#b30000;")
      } else {
        shiny::p(txt, class = "petit")
      }
    })

    params <- shiny::reactive({
      if (length(input$actives) == 0) return(NULL)
      d <- df()
      vars <- c(input$actives, input$sups)
      list(
        objet_name = nom_objet(), type = type(), base = input$base,
        actives = input$actives, sups = setdiff(input$sups, input$actives),
        n_axes = if (is.na(input$n_axes)) 2 else input$n_axes,
        centrer_reduire = isTRUE(input$cr), k = input$k,
        poids = if (type() == "df") input$poids else NULL,
        labelled_present = any(vapply(d[vars], function(x) !is.null(attr(x, "labels", exact = TRUE)), logical(1)))
      )
    })

    # --- calcul de l'arbre (au clic) : on garde l'environnement pour la suite
    env_calcul <- shiny::reactiveVal(NULL)
    erreur <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$calculer, {
      p <- params()
      if (is.null(p)) return(erreur("Choisissez d'abord les variables actives (onglet 1)."))
      s <- do.call(classr_code, p)
      e <- new.env(parent = .GlobalEnv)
      assign(p$objet_name, obj(), envir = e)
      erreur(NULL)
      shiny::withProgress(message = "Calcul de la CAH...", {
        ok <- tryCatch({
          eval(parse(text = paste(c(s$packages, s$preparation, s$distance, 'cah <- hclust(dist_cah, "ward.D2")'), collapse = "\n")), envir = e)
          TRUE
        }, error = function(err) {
          erreur(conditionMessage(err))
          FALSE
        })
      })
      env_calcul(if (ok) e else NULL)
    })

    output$message <- shiny::renderUI({
      if (!is.null(erreur())) shiny::p(shiny::icon("triangle-exclamation"), "Erreur : ", erreur(), style = "color:#b30000;")
    })
    output$dendro <- shiny::renderPlot({
      e <- shiny::req(env_calcul())
      graphics::plot(e$cah, labels = FALSE, main = "Dendrogramme (méthode de Ward)", xlab = "", sub = "")
    })
    output$inertie <- shiny::renderPlot({
      e <- shiny::req(env_calcul())
      print(guideR::plot_inertia_from_tree(e$cah))
    })

    classes <- shiny::reactive({
      e <- shiny::req(env_calcul())
      factor(stats::cutree(e$cah, input$k))
    })
    output$dendro_k <- shiny::renderPlot({
      e <- shiny::req(env_calcul())
      graphics::plot(e$cah, labels = FALSE, main = sprintf("Découpage en %d classes", input$k), xlab = "", sub = "")
      stats::rect.hclust(e$cah, k = input$k, border = 2:(input$k + 1))
    })
    output$plan <- shiny::renderPlot({
      e <- shiny::req(env_calcul())
      if (is.null(e$acm)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "Le plan factoriel n'existe que pour une CAH sur les coordonnées d'une ACM.")
        return(invisible())
      }
      p <- GDAtools::ggcloud_indiv(e$acm, col = "lightgrey")
      print(GDAtools::ggadd_chulls(p, e$acm, classes()))
    })
    output$effectifs <- shiny::renderTable({
      t <- table(classes())
      data.frame(Classe = names(t), Effectif = as.integer(t), `%` = round(100 * as.integer(t) / sum(t), 1), check.names = FALSE)
    }, spacing = "xs")

    tableau <- shiny::eventReactive(input$decrire, {
      e <- shiny::req(env_calcul())
      s <- do.call(classr_code, utils::modifyList(params(), list(k = input$k)))
      tryCatch({
        e$dcah$classe <- classes()
        txt <- sub("^## [^\n]*\n", "", s$tableau)
        res <- eval(parse(text = txt), envir = e)
        shiny::HTML(gt::as_raw_html(gtsummary::as_gt(res), inline_css = TRUE))
      }, error = function(err) shiny::p("Erreur : ", conditionMessage(err), style = "color:#b30000;"))
    })
    output$tableau <- shiny::renderUI(tableau())

    code <- shiny::reactive({
      p <- params()
      if (is.null(p)) return("# Choisissez les variables actives (onglet 1).")
      classr_code_texte(do.call(classr_code, p))
    })
    output$code <- shiny::renderText(fusionner_code(code(), pkgs_sel()))

    shiny::observeEvent(input$done, {
      brut <- code()
      valide <- !startsWith(brut, "# Choisissez")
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

  shiny::runGadget(ui, server, viewer = viewer_pcf("ClassR", largeur = 1200, hauteur = 850), stopOnCancel = FALSE)
}

#' Version « Addins » de ClassR()
#' @export
ClassR_addin <- function() ClassR()
