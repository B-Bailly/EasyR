# ---------------------------------------------------------------------------
# RecodeR.R : recoder plusieurs variables à la suite, en clic-bouton
#
# Sur le modèle de questionr::irec(), mais pour plusieurs variables à la
# suite, et sur une base de données comme sur un design pondéré : le code
# produit s'adapte automatiquement au type d'objet.
# ---------------------------------------------------------------------------

TEXTE_MODES <- paste(
  "Renommer / regrouper : pour une variable catégorielle. On donne un nouveau nom à chaque modalité ; donner le même nom à plusieurs modalités les regroupe ; laisser vide transforme la modalité en NA.",
  "Découper en classes : pour une variable continue (âge, nombre de livres...). On indique les bornes des classes.",
  "Changer seulement le format : numeric, factor ou character, sans toucher aux valeurs.",
  sep = "\n\n"
)

#' Recoder des variables à la chaîne, en « clic-bouton »
#'
#' Ouvre une interface pour recoder plusieurs variables l'une après l'autre :
#' renommer ou regrouper des modalités, gérer les valeurs manquantes,
#' réordonner les modalités, découper une variable continue en classes, ou
#' changer de format. Le code est généré au fur et à mesure et inséré dans le
#' script à la fermeture.
#'
#' La fonction s'applique à une base de données ou à un design pondéré
#' (survey ou srvyr) : le code s'adapte automatiquement (\code{d$x <- ...}
#' pour une base, \code{update()} pour un design survey, \code{mutate()} pour
#' un design srvyr).
#'
#' @param objet une base de données ou un design. S'il est absent,
#'   l'interface propose les objets présents dans l'environnement.
#' @param executer si TRUE, le code est aussi exécuté à la fermeture
#' @return le code généré, de manière invisible
#' @examples
#' \dontrun{
#' RecodeR(d)
#' RecodeR(dw) # un design pondéré
#' }
#' @export
RecodeR <- function(objet = NULL, executer = TRUE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  pk <- packages_fonction("RecodeR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML("
      .petit { color: #666; font-size: 0.85em; }
      .ligne-mod { margin-bottom: -10px; }
      pre { white-space: pre-wrap; }
    "))),
    miniUI::gadgetTitleBar(
      "Recoder des variables à la chaîne",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      miniUI::miniTabPanel(
        "1. Variables", icon = shiny::icon("list-check"),
        miniUI::miniContentPanel(
          if (is.null(nom_init)) {
            shiny::selectInput("objet_name", "Base de données ou design", choices = objets_dispo())
          },
          shiny::uiOutput("type_objet"),
          shiny::selectizeInput(
            "vars",
            shiny::tagList("Variables à recoder, dans l'ordre", aide("Tapez une partie du nom ou de l'intitulé. Les variables seront présentées une par une, dans l'ordre où vous les sélectionnez.")),
            choices = NULL, multiple = TRUE, width = "100%",
            options = list(placeholder = "Rechercher : sexe, b2, age...", plugins = list("remove_button"))
          ),
          shiny::tableOutput("table_meta")
        )
      ),
      miniUI::miniTabPanel(
        "2. Recodage", icon = shiny::icon("pen-to-square"),
        miniUI::miniContentPanel(
          shiny::fluidRow(
            shiny::column(3, shiny::actionButton("prec", "Précédente", icon = shiny::icon("arrow-left"), width = "100%")),
            shiny::column(6, shiny::h4(shiny::textOutput("position"), style = "text-align:center; margin-top:5px;")),
            shiny::column(3, shiny::actionButton("suiv", "Suivante", icon = shiny::icon("arrow-right"), width = "100%"))
          ),
          shiny::hr(),
          shiny::fluidRow(
            shiny::column(7, shiny::uiOutput("ui_var")),
            shiny::column(5,
              shiny::h5("Aperçu du résultat", aide("Le tableau croise l'ancienne et la nouvelle variable : il permet de vérifier chaque correspondance. Il est calculé en exécutant le code généré lui-même.")),
              shiny::tableOutput("apercu")
            )
          )
        )
      ),
      miniUI::miniTabPanel(
        "3. Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::p("Voici le code de tous les recodages. En cliquant sur ", shiny::strong("Terminé"), ", il sera inséré dans votre script."),
          shiny::checkboxInput("executer", "Exécuter aussi le code en fermant la fenêtre", value = executer),
          shiny::verbatimTextOutput("code")
        )
      )
    )
  )

  server <- function(input, output, session) {

    # packages cochés dans l'onglet 0. Packages
    pkgs_sel <- shiny::reactive(packages_choisis(input, pk))

    nom_objet <- shiny::reactive({
      if (!is.null(nom_init)) nom_init else shiny::req(input$objet_name)
    })
    obj <- shiny::reactive({
      if (!is.null(objet)) objet else get(nom_objet(), envir = .GlobalEnv)
    })
    type <- shiny::reactive(type_source(obj()))
    df <- shiny::reactive(donnees_source(obj()))

    output$type_objet <- shiny::renderUI({
      shiny::p(shiny::icon("circle-check"), sprintf(
        "%s est %s : le code sera adapté automatiquement.", nom_objet(), libelle_source(type())
      ), class = "petit")
    })

    shiny::observe({
      d <- df()
      shiny::updateSelectizeInput(session, "vars", choices = choix_variables(d), server = TRUE)
    })

    cache <- new.env()
    meta_de <- function(v) {
      cle <- paste(nom_objet(), v, sep = "::")
      if (is.null(cache[[cle]])) cache[[cle]] <- BaseR_meta(df()[[v]])
      cache[[cle]]
    }

    output$table_meta <- shiny::renderTable({
      vars <- input$vars
      if (length(vars) == 0) return(NULL)
      m <- lapply(vars, meta_de)
      data.frame(
        Variable = vars,
        Intitulé = vapply(m, `[[`, "", "label"),
        Format = vapply(m, `[[`, "", "classe"),
        `Valeurs différentes` = vapply(m, `[[`, 0L, "n_dist"),
        `NA (%)` = vapply(m, function(x) x$pct_na, numeric(1)),
        check.names = FALSE
      )
    }, striped = TRUE, spacing = "xs")

    # --- navigation entre les variables
    pos <- shiny::reactiveVal(1)
    shiny::observeEvent(input$vars, {
      if (pos() > length(input$vars)) pos(max(1, length(input$vars)))
    }, ignoreNULL = FALSE)
    shiny::observeEvent(input$prec, pos(max(1, pos() - 1)))
    shiny::observeEvent(input$suiv, pos(min(length(input$vars), pos() + 1)))
    var_courante <- shiny::reactive({
      vars <- input$vars
      if (length(vars) == 0) return(NULL)
      vars[min(pos(), length(vars))]
    })
    output$position <- shiny::renderText({
      v <- var_courante()
      if (is.null(v)) "Sélectionnez des variables (onglet 1)" else sprintf("%s  (%d / %d)", v, min(pos(), length(input$vars)), length(input$vars))
    })

    # identifiants des champs : numéro de colonne de la variable (les noms
    # peuvent contenir des accents) + numéro de modalité
    k_de <- function(v) match(v, names(df()))
    id <- function(prefixe, v, j = NULL) paste0(prefixe, "_", k_de(v), if (!is.null(j)) paste0("_", j))
    val <- function(identifiant, defaut) {
      x <- input[[identifiant]]
      if (is.null(x)) defaut else x
    }

    MAX_MOD <- 60

    output$ui_var <- shiny::renderUI({
      v <- var_courante()
      if (is.null(v)) return(NULL)
      x <- df()[[v]]
      m <- meta_de(v)
      cat_ok <- m$n_dist <= MAX_MOD
      mode_defaut <- if (est_categorielle(x) && cat_ok) "modalites" else if (is.numeric(x)) "classes" else "modalites"
      id_mode <- id("mode", v)
      cond <- function(valeur) sprintf("input['%s'] == '%s'", id_mode, valeur)

      # --- modalités
      ui_modalites <- if (cat_ok) {
        mods <- modalites(x)
        s_init <- shiny::isolate(spec_de(v))
        ordre_init <- if (identical(s_init$mode, "modalites")) unique(s_init$correspondances[nzchar(s_init$correspondances)]) else mods
        effectifs <- table(if (m$labelled) labelled::to_factor(x) else x)
        shiny::tagList(
          shiny::h5("Nouveaux intitulés", aide("Même intitulé pour plusieurs modalités : elles sont regroupées. Intitulé vide : la modalité devient NA (valeur manquante).")),
          lapply(seq_along(mods), function(j) {
            idj <- id("mod", v, j)
            n_j <- if (mods[j] %in% names(effectifs)) effectifs[[mods[j]]] else 0
            shiny::fluidRow(
              class = "ligne-mod",
              shiny::column(5, shiny::span(mods[j]), shiny::span(sprintf(" (n = %s)", n_j), class = "petit")),
              shiny::column(7, shiny::textInput(idj, NULL, value = shiny::isolate(val(idj, mods[j])), width = "100%"))
            )
          }),
          shiny::br(),
          shiny::textInput(
            id("na", v),
            shiny::tagList("Les valeurs manquantes (NA) deviennent la modalité :", aide("Laissez vide pour garder les NA. Utile quand les NA correspondent à des personnes non concernées par la question (filtre du questionnaire) : on peut en faire une modalité « Non concerné·e ».")),
            value = shiny::isolate(val(id("na", v), ""))
          ),
          shiny::selectizeInput(
            id("ordre", v),
            shiny::tagList("Ordre des modalités (facultatif)", aide("Cliquez sur les nouvelles modalités dans l'ordre souhaité. Les modalités non choisies viendront ensuite, dans leur ordre actuel. La première modalité sert de référence dans les régressions.")),
            choices = ordre_init, selected = shiny::isolate(input[[id("ordre", v)]]),
            multiple = TRUE, width = "100%",
            options = list(plugins = list("remove_button"))
          )
        )
      } else {
        shiny::p(sprintf("Cette variable a %d valeurs différentes : trop pour les recoder une à une. Découpez-la plutôt en classes.", m$n_dist))
      }

      # --- classes
      ui_classes <- if (is.numeric(x)) {
        q <- stats::quantile(x, c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
        shiny::tagList(
          shiny::p(sprintf("Min : %s ; 1er quartile : %s ; médiane : %s ; 3e quartile : %s ; max : %s",
                           q[1], q[2], q[3], q[4], q[5]), class = "petit"),
          shiny::textInput(
            id("bornes", v),
            shiny::tagList("Bornes des classes, séparées par des virgules", aide("Exemple pour l'âge : 15, 25, 40, 60, 100. Par défaut, les classes sont de la forme (a, b] : la borne de droite est incluse. Les bornes proposées sont les quartiles.")),
            value = shiny::isolate(val(id("bornes", v), paste(signif(unique(q), 4), collapse = ", ")))
          ),
          shiny::checkboxInput(id("lowest", v), "Inclure la plus petite valeur dans la première classe (include.lowest)", value = shiny::isolate(val(id("lowest", v), TRUE))),
          shiny::checkboxInput(id("right", v), "Classes fermées à droite, (a, b] (sinon [a, b))", value = shiny::isolate(val(id("right", v), TRUE))),
          shiny::textInput(
            id("etiq", v),
            shiny::tagList("Noms des classes (facultatif), séparés par des points-virgules", aide("Exemple : 15-25 ans ; 26-40 ans ; 41-60 ans ; plus de 60 ans. Il faut autant de noms que de classes (nombre de bornes moins un).")),
            value = shiny::isolate(val(id("etiq", v), ""))
          )
        )
      } else {
        shiny::p("Le découpage en classes ne s'applique qu'aux variables numériques.")
      }

      shiny::tagList(
        shiny::strong(v), if (nzchar(m$label)) shiny::span(paste0(" — ", m$label)),
        shiny::p(sprintf("Format : %s ; %d valeurs différentes ; %s %% de NA", m$classe, m$n_dist, m$pct_na), class = "petit"),
        shiny::textInput(id("nom", v), "Nom de la nouvelle variable", value = shiny::isolate(val(id("nom", v), paste0(v, "_rec")))),
        shiny::radioButtons(
          id_mode,
          shiny::tagList("Type de recodage", aide(TEXTE_MODES)),
          choices = c(
            "Renommer / regrouper des modalités" = "modalites",
            "Découper en classes" = "classes",
            "Changer seulement le format" = "format",
            "Ne pas recoder cette variable" = "aucun"
          ),
          selected = shiny::isolate(val(id_mode, mode_defaut))
        ),
        shiny::conditionalPanel(cond("modalites"), ui_modalites),
        shiny::conditionalPanel(cond("classes"), ui_classes),
        shiny::conditionalPanel(
          cond("format"),
          shiny::selectInput(
            id("cible", v),
            shiny::tagList("Nouveau format", aide(TEXTE_FORMATS)),
            choices = c("numeric", "factor", "character"),
            selected = shiny::isolate(val(id("cible", v), if (m$suggestion != "garder") m$suggestion else "factor"))
          ),
          shiny::p(m$raison, class = "petit")
        )
      )
    })

    # --- spécification de recodage d'une variable, d'après les champs remplis
    spec_de <- function(v) {
      x <- df()[[v]]
      m <- meta_de(v)
      mode <- val(id("mode", v), "aucun") # variable jamais affichée : pas de recodage
      spec <- list(var = v, new_name = val(id("nom", v), paste0(v, "_rec")), mode = mode)
      if (mode == "modalites") {
        if (m$n_dist > MAX_MOD) return(utils::modifyList(spec, list(mode = "aucun")))
        mods <- modalites(x)
        nouveaux <- vapply(seq_along(mods), function(j) trimws(val(id("mod", v, j), mods[j])), character(1))
        spec$depart <- if (m$labelled) "labelled" else if (is.factor(x)) "factor" else "character"
        spec$correspondances <- stats::setNames(nouveaux, mods)
        spec$na_level <- trimws(val(id("na", v), ""))
        spec$ordre <- val(id("ordre", v), character(0))
      } else if (mode == "classes") {
        bornes <- suppressWarnings(as.numeric(strsplit(val(id("bornes", v), ""), ",")[[1]]))
        spec$bornes <- sort(unique(bornes[!is.na(bornes)]))
        etiq <- trimws(strsplit(val(id("etiq", v), ""), ";")[[1]])
        etiq <- etiq[nzchar(etiq)]
        spec$etiquettes <- if (length(etiq) == length(spec$bornes) - 1) etiq else character(0)
        spec$include_lowest <- val(id("lowest", v), TRUE)
        spec$right <- val(id("right", v), TRUE)
      } else if (mode == "format") {
        spec$cible <- val(id("cible", v), "factor")
        spec$classe <- m$classe
        spec$labelled <- m$labelled
      }
      spec
    }

    # --- la liste « ordre » propose les nouvelles modalités de la variable courante
    shiny::observe({
      v <- var_courante()
      if (is.null(v)) return()
      s <- spec_de(v)
      if (s$mode != "modalites") return()
      nouveaux <- unique(s$correspondances[nzchar(s$correspondances)])
      if (nzchar(s$na_level)) nouveaux <- c(nouveaux, s$na_level)
      deja <- shiny::isolate(input[[id("ordre", v)]])
      shiny::updateSelectizeInput(session, id("ordre", v), choices = nouveaux, selected = intersect(deja, nouveaux))
    })

    output$apercu <- shiny::renderTable({
      v <- var_courante()
      if (is.null(v)) return(NULL)
      s <- spec_de(v)
      x <- df()[[v]]
      res <- recode_apercu(s, x)
      if (is.null(res)) return(data.frame(Message = "Pas de recodage pour cette variable."))
      if (inherits(res, "erreur_apercu")) return(data.frame(Erreur = as.character(res)))
      if (is.numeric(res)) {
        return(data.frame(Indicateur = names(summary(res)), Valeur = as.numeric(summary(res))))
      }
      ancien <- if (!is.null(attr(x, "labels", exact = TRUE))) labelled::to_factor(x) else x
      if (length(unique(ancien)) <= MAX_MOD) {
        tab <- as.data.frame(table(Ancienne = ancien, Nouvelle = res, useNA = "ifany"), stringsAsFactors = FALSE)
        tab <- tab[tab$Freq > 0, ]
        names(tab)[3] <- "n"
        tab
      } else {
        tab <- as.data.frame(table(Nouvelle = res, useNA = "ifany"))
        names(tab)[2] <- "n"
        tab
      }
    }, spacing = "xs")

    code <- shiny::reactive({
      vars <- input$vars
      if (length(vars) == 0) return("# Sélectionnez des variables (onglet 1).")
      recode_code(nom_objet(), type(), lapply(vars, spec_de))
    })
    output$code <- shiny::renderText(fusionner_code(code(), pkgs_sel()))

    shiny::observeEvent(input$done, {
      brut <- code()
      valide <- !startsWith(brut, "# ")
      pk_sel <- pkgs_sel()
      charger_packages(pk_sel)
      # code complet ; si rien n'a été choisi, seulement le chargement des packages
      txt <- if (valide) fusionner_code(brut, pk_sel) else code_packages(pk_sel)
      if (nzchar(txt)) inserer_code(txt)
      if (valide && isTRUE(input$executer)) {
        if (!"package:forcats" %in% search()) {
          message("Le code a été inséré mais pas exécuté : chargez d'abord le tidyverse (library(tidyverse)), ou cochez-le dans l'onglet 0. Packages.")
        } else {
          executer_code(txt)
        }
      }
      shiny::stopApp(invisible(txt))
    })
    shiny::observeEvent(input$cancel, shiny::stopApp(invisible(NULL)))
  }

  shiny::runGadget(ui, server, viewer = viewer_pcf("RecodeR"), stopOnCancel = FALSE)
}

#' Version « Addins » de RecodeR()
#' @export
RecodeR_addin <- function() RecodeR(executer = TRUE)
