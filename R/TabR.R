# ---------------------------------------------------------------------------
# TabR.R : tableaux gtsummary en clic-bouton, avec aperçu en temps réel
# ---------------------------------------------------------------------------

STATS_CAT <- c(
  "% (effectif)" = "{p} % ({n})",
  "%" = "{p} %",
  "effectif (%)" = "{n} ({p} %)",
  "effectif" = "{n}",
  "% (effectif / total)" = "{p} % ({n} / {N})"
)
STATS_CONT <- c(
  "moyenne (écart-type)" = "{mean} ({sd})",
  "médiane [Q1 ; Q3]" = "{median} [{p25} ; {p75}]",
  "moyenne [Q1 ; médiane ; Q3]" = "{mean} [{p25} ; {median} ; {p75}]",
  "moyenne" = "{mean}",
  "médiane" = "{median}"
)
STATS_CONT2 <- c(
  "Moyenne (écart-type)" = "{mean} ({sd})",
  "Médiane [Q1 ; Q3]" = "{median} [{p25} ; {p75}]",
  "Minimum - maximum" = "{min} - {max}"
)

#' Tableaux gtsummary en « clic-bouton », avec aperçu en temps réel
#'
#' Ouvre une interface pour construire un tri à plat ou un tableau croisé avec
#' gtsummary : variables, statistiques, décimales, valeurs manquantes, tests,
#' intervalles de confiance, intitulés, titre, sous-titre, lecture, champ et
#' source. L'aperçu du tableau est mis à jour à chaque modification. Le code
#' généré contient les exports choisis (Word, Excel, image, html, pdf).
#' Fonctionne sur une base de données (tbl_summary) ou un design pondéré
#' (tbl_svysummary).
#'
#' @param objet une base de données ou un design pondéré
#' @param executer si TRUE, le code est aussi exécuté à la fermeture (et les fichiers exportés)
#' @return le code généré, de manière invisible
#' @export
TabR <- function(objet = NULL, executer = FALSE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  section <- function(titre, ...) shiny::tagList(shiny::h5(titre, style = "margin-top:14px; border-bottom:1px solid #ddd;"), ...)

  pk <- packages_fonction("TabR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML("
      .petit { color:#666; font-size:0.85em; }
      pre { white-space: pre-wrap; }
      .colonne-options { height: calc(100vh - 110px); overflow-y: auto; padding-right: 10px; }
      .colonne-apercu { height: calc(100vh - 110px); overflow: auto; }
    "))),
    miniUI::gadgetTitleBar(
      "TabR : tableaux gtsummary",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      miniUI::miniTabPanel(
        "Tableau", icon = shiny::icon("table"),
        miniUI::miniContentPanel(
          shiny::fluidRow(
            shiny::column(
              4, class = "colonne-options",
              section("Données",
                if (is.null(nom_init)) shiny::selectInput("objet_name", NULL, choices = objets_dispo()),
                shiny::uiOutput("type_objet")
              ),
              section("Variables",
                shiny::selectizeInput("include", shiny::tagList("Variables en lignes", aide("Les variables décrites dans le tableau. Pour un tableau croisé, ce sont en général les variables à expliquer (pratiques), ou au contraire les variables sociodémographiques, selon le sens de lecture voulu.")),
                                      choices = NULL, multiple = TRUE, width = "100%",
                                      options = list(plugins = list("remove_button"), placeholder = "Rechercher...")),
                shiny::selectizeInput("by", shiny::tagList("Variable en colonnes (facultatif)", aide("Laissez vide pour un tri à plat. Une variable en colonnes donne un tableau croisé : une colonne par modalité.")),
                                      choices = NULL, width = "100%")
              ),
              section("Statistiques",
                shiny::selectInput("stat_cat", "Variables catégorielles", choices = STATS_CAT),
                shiny::conditionalPanel("!input.continuous2", shiny::selectInput("stat_cont", "Variables continues", choices = STATS_CONT)),
                shiny::checkboxInput("continuous2", shiny::tagList("Variables continues sur plusieurs lignes", aide("Format continuous2 : une ligne par statistique, plus lisible quand on en affiche plusieurs.")), FALSE),
                shiny::conditionalPanel("input.continuous2", shiny::checkboxGroupInput("stat_cont2", NULL, choices = STATS_CONT2, selected = STATS_CONT2[1:2])),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput("dec_pct", "Décimales des %", 1, min = 0, max = 3)),
                  shiny::column(6, shiny::numericInput("dec_cont", "Décimales (continues)", 1, min = 0, max = 3))
                ),
                shiny::conditionalPanel(
                  "input.by != ''",
                  shiny::radioButtons("percent", shiny::tagList("Pourcentages", aide("En colonne : chaque colonne fait 100 % (« parmi les femmes, X % ... »). En ligne : chaque ligne fait 100 %. Par convention, on calcule les pourcentages selon la variable indépendante (lecture directe).")),
                                      choices = c("en colonne" = "column", "en ligne" = "row", "sur le total" = "cell"), inline = TRUE)
                ),
                shiny::uiOutput("ui_non_ponderes"),
                shiny::checkboxInput("tri_frequence", "Trier les modalités par fréquence", FALSE)
              ),
              section("Valeurs manquantes",
                shiny::radioButtons("missing", NULL, inline = TRUE,
                                    choices = c("ne pas afficher" = "no", "afficher s'il y en a" = "ifany", "toujours afficher" = "always")),
                shiny::conditionalPanel("input.missing != 'no'", shiny::textInput("missing_text", "Intitulé", value = "Valeurs manquantes"))
              ),
              section("Ajouts",
                shiny::conditionalPanel("input.by != ''",
                  shiny::checkboxInput("opt_p", shiny::tagList("Tests de significativité (p-value)", aide("add_p() : test du khi² pour les variables catégorielles (adapté aux données pondérées sur un design), test de comparaison pour les continues. La note sous le tableau indique le test utilisé.")), FALSE),
                  shiny::uiOutput("ui_simuler"),
                  shiny::checkboxInput("opt_overall", "Colonne « Ensemble »", FALSE)
                ),
                shiny::checkboxInput("opt_ci", shiny::tagList("Intervalles de confiance", aide("add_ci() : intervalle de confiance à 95 % de chaque pourcentage et de chaque moyenne.")), FALSE),
                shiny::checkboxInput("opt_n", "Colonne du nombre de réponses (add_n)", FALSE),
                shiny::checkboxInput("opt_entetes", "Effectifs dans les en-têtes de colonnes", TRUE),
                shiny::checkboxInput("opt_gras", "Intitulés des variables en gras", TRUE),
                shiny::checkboxInput("opt_italique", "Modalités en italique", FALSE)
              ),
              section("Titre et notes",
                shiny::textInput("titre", "Titre", width = "100%"),
                shiny::textInput("sous_titre", "Sous-titre", width = "100%"),
                shiny::textAreaInput("lecture", shiny::tagList("Lecture", aide("Une phrase qui lit une case du tableau, par exemple : « 35,1 % des femmes ont pratiqué la danse au cours de leur vie, contre 23,7 % des hommes. » Le mot « Lecture : » est ajouté automatiquement.")), rows = 2, width = "100%"),
                shiny::textInput("champ", shiny::tagList("Champ", aide("La population sur laquelle portent les chiffres, par exemple : « personnes de 15 ans et plus résidant en France métropolitaine ».")), width = "100%"),
                shiny::textInput("source", "Source", value = "", placeholder = "PCF 2018, ministère de la Culture", width = "100%")
              ),
              section("Aperçu",
                shiny::checkboxInput("auto", shiny::tagList("Mettre à jour l'aperçu automatiquement", aide("Sur un ordinateur peu puissant ou avec beaucoup de variables (surtout sur un design avec des tests), décochez et utilisez le bouton.")), TRUE),
                shiny::actionButton("actualiser", "Actualiser l'aperçu", icon = shiny::icon("rotate"))
              )
            ),
            shiny::column(
              8, class = "colonne-apercu",
              shiny::uiOutput("message"),
              shiny::uiOutput("apercu")
            )
          )
        )
      ),
      miniUI::miniTabPanel(
        "Intitulés", icon = shiny::icon("tag"),
        miniUI::miniContentPanel(
          shiny::h5("Intitulés des variables dans le tableau", aide("Par défaut : l'étiquette de la variable (labelled), ou son nom. Laissez vide pour garder ce défaut.")),
          shiny::uiOutput("ui_labels")
        )
      ),
      miniUI::miniTabPanel(
        "Exports et code", icon = shiny::icon("file-export"),
        miniUI::miniContentPanel(
          shiny::checkboxGroupInput(
            "exports", shiny::tagList("Exports à inclure dans le code", aide("Word : document .docx modifiable (package flextable). Excel : .xlsx (packages huxtable et openxlsx). Image .png et pdf : packages webshot2 et un navigateur Chrome ou Edge installé. Html : une page web.")),
            choices = c("Word (.docx)" = "docx", "Excel (.xlsx)" = "xlsx", "Image (.png)" = "png", "Page web (.html)" = "html", "PDF (.pdf)" = "pdf"),
            selected = "docx", inline = TRUE
          ),
          shiny::fluidRow(
            shiny::column(4, shiny::textInput("dossier", "Dossier", value = "Sorties")),
            shiny::column(4, shiny::textInput("fichier", "Nom des fichiers (sans extension)", value = "tableau")),
            shiny::column(4, shiny::textInput("nom", "Nom de l'objet tableau", value = "tab"))
          ),
          shiny::checkboxInput("executer", "Exécuter aussi le code en fermant la fenêtre (crée les fichiers)", value = executer),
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
      shiny::p(shiny::icon("circle-check"), sprintf("%s est %s : %s.", nom_objet(), libelle_source(type()),
        if (type() == "df") "tbl_summary()" else "tbl_svysummary(), résultats pondérés"), class = "petit")
    })
    output$ui_non_ponderes <- shiny::renderUI({
      if (type() == "df") return(NULL)
      shiny::checkboxInput("non_ponderes", shiny::tagList("Effectifs non pondérés", aide("Sur un design, {n} est un effectif pondéré (en milliers ou millions de personnes) : il ne faut pas le publier. Cochez pour afficher le nombre réel d'enquêté·es ({n_unweighted}).")), TRUE)
    })
    output$ui_simuler <- shiny::renderUI({
      if (type() != "df" || !isTRUE(input$opt_p)) return(NULL)
      shiny::checkboxInput("opt_simuler", shiny::tagList("Khi² avec p-value simulée", aide("Quand certaines cases ont de petits effectifs, la p-value du khi² est calculée par simulation (simulate.p.value = TRUE). Non disponible sur un design : il faut alors regrouper des modalités.")), FALSE)
    })

    shiny::observe({
      ch <- choix_variables(df())
      shiny::updateSelectizeInput(session, "include", choices = ch, selected = shiny::isolate(input$include), server = TRUE)
      shiny::updateSelectizeInput(session, "by", choices = c("(aucune)" = "", ch), selected = shiny::isolate(input$by), server = TRUE)
    })

    id_lab <- function(v) paste0("lab_", match(v, names(df())))
    output$ui_labels <- shiny::renderUI({
      vars <- input$include
      if (length(vars) == 0) return(shiny::p("Choisissez d'abord les variables (onglet Tableau)."))
      lapply(vars, function(v) {
        defaut <- var_label_or_empty(df()[[v]])
        shiny::fluidRow(
          shiny::column(3, shiny::strong(v)),
          shiny::column(9, shiny::textInput(id_lab(v), NULL, width = "100%",
                                            value = shiny::isolate(if (is.null(input[[id_lab(v)]])) "" else input[[id_lab(v)]]),
                                            placeholder = if (nzchar(defaut)) defaut else v))
        )
      })
    })

    params <- shiny::reactive({
      inc <- input$include
      if (length(inc) == 0) return(NULL)
      by <- if (is.null(input$by) || !nzchar(input$by)) NULL else input$by
      inc <- setdiff(inc, by)
      if (length(inc) == 0) return(NULL)
      labels <- stats::setNames(vapply(inc, function(v) {
        x <- input[[id_lab(v)]]
        if (is.null(x)) "" else trimws(x)
      }, character(1)), inc)
      list(
        objet_name = nom_objet(), type = type(), include = inc, by = by, labels = labels,
        stat_cat = input$stat_cat, stat_cont = input$stat_cont,
        continuous2 = isTRUE(input$continuous2),
        stat_cont2 = if (length(input$stat_cont2) > 0) input$stat_cont2 else STATS_CONT2[1],
        dec_pct = if (is.na(input$dec_pct)) 1 else input$dec_pct,
        dec_cont = if (is.na(input$dec_cont)) 1 else input$dec_cont,
        percent = input$percent,
        non_ponderes = !isFALSE(input$non_ponderes),
        missing = input$missing, missing_text = input$missing_text,
        tri_frequence = isTRUE(input$tri_frequence),
        options = c(overall = isTRUE(input$opt_overall), n = isTRUE(input$opt_n), p = isTRUE(input$opt_p),
                    simuler_p = isTRUE(input$opt_simuler), ci = isTRUE(input$opt_ci),
                    gras = isTRUE(input$opt_gras), italique = isTRUE(input$opt_italique),
                    entetes = isTRUE(input$opt_entetes)),
        titre = trimws(input$titre), sous_titre = trimws(input$sous_titre),
        lecture = trimws(input$lecture), champ = trimws(input$champ), source = trimws(input$source),
        exports = input$exports,
        fichier = if (nzchar(input$fichier)) input$fichier else "tableau",
        dossier = if (nzchar(input$dossier)) input$dossier else "Sorties",
        nom = if (nzchar(input$nom)) input$nom else "tab"
      )
    })

    # --- l'aperçu : recalculé une seconde après la dernière modification
    #     (debounce), ou seulement au clic si la mise à jour automatique est décochée
    params_lents <- shiny::debounce(params, 1000)
    declencheur <- shiny::reactive({
      if (isTRUE(input$auto)) {
        params_lents()
      } else {
        input$actualiser
        shiny::isolate(params())
      }
    })

    apercu <- shiny::reactive({
      p <- declencheur()
      if (is.null(p)) return(list(html = NULL, erreur = NULL))
      p$exports <- character(0) # l'aperçu n'exporte rien
      s <- do.call(tab_code, p)
      e <- new.env(parent = .GlobalEnv)
      assign(p$objet_name, obj(), envir = e)
      res <- list(html = NULL, erreur = NULL)
      shiny::withProgress(message = "Calcul du tableau...", {
        tryCatch({
          eval(parse(text = paste(c(s$packages, s$tableau, s$rendu), collapse = "\n")), envir = e)
          g <- get(paste0(p$nom, "_gt"), envir = e)
          res$html <- shiny::HTML(gt::as_raw_html(g, inline_css = TRUE))
        }, error = function(err) res$erreur <<- conditionMessage(err))
      })
      res
    })

    output$apercu <- shiny::renderUI({
      a <- apercu()
      if (is.null(a$html) && is.null(a$erreur)) {
        return(shiny::p("Choisissez des variables : l'aperçu du tableau s'affichera ici.", class = "petit"))
      }
      a$html
    })
    output$message <- shiny::renderUI({
      a <- apercu()
      if (!is.null(a$erreur)) shiny::p(shiny::icon("triangle-exclamation"), "Erreur : ", a$erreur, style = "color:#b30000;")
    })

    code <- shiny::reactive({
      p <- params()
      if (is.null(p)) return("# Choisissez au moins une variable (onglet Tableau).")
      tab_code_texte(do.call(tab_code, p))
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

  shiny::runGadget(ui, server, viewer = viewer_pcf("TabR", largeur = 1300, hauteur = 900), stopOnCancel = FALSE)
}

#' Version « Addins » de TabR()
#' @export
TabR_addin <- function() TabR()
