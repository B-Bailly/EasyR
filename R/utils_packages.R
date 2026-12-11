# ---------------------------------------------------------------------------
# utils_packages.R : la page « 0. Packages », commune à toutes les applications
#
# Chaque application commence par demander : « Voulez-vous charger les
# packages nécessaires à la fonction ? ». Les packages qui ne sont pas encore
# chargés sont cochés automatiquement. Les packages cochés sont :
#   - chargés en cliquant sur Terminé (library()) ;
#   - ajoutés en tête du code généré, pour que le script reste complet.
# Un package qui n'est pas installé n'est pas proposé à la case : la page
# affiche la commande install.packages() à lancer.
# ---------------------------------------------------------------------------

#' À quoi sert chaque package (texte affiché à côté de la case)
#' @noRd
PACKAGES_ROLES <- c(
  tidyverse  = "manipuler les données : select(), mutate(), fct_recode(), case_when()...",
  labelled   = "étiquettes de variables et de valeurs : to_factor(), look_for()",
  survey     = "données pondérées : svydesign(), svyglm()...",
  srvyr      = "designs pondérés avec la syntaxe du tidyverse : as_survey_design()",
  gtsummary  = "tableaux : tbl_summary(), tbl_svysummary(), tbl_regression()",
  ggstats    = "graphique des coefficients : ggcoef_model()",
  car        = "contrôle de la multicolinéarité : vif()",
  guideR     = "step_with_na(), plot_inertia_from_tree()",
  FactoMineR = "analyses factorielles : MCA(), CA(), PCA()",
  factoextra = "graphiques des analyses factorielles : fviz_eig(), fviz_contrib()...",
  GDAtools   = "ACM spécifique et graphiques : speMCA(), modif.rate(), ggcloud_indiv()",
  explor     = "exploration interactive des résultats : explor()"
)

#' Les packages dont le code d'une application a besoin
#'
#' @param fonction nom de l'application ("BaseR", "RecodeR"...)
#' @param objet l'objet passé à l'application (ou NULL)
#' @return un vecteur de noms de packages
#' @noRd
packages_fonction <- function(fonction, objet = NULL) {
  p <- switch(fonction,
    BaseR   = "tidyverse",  # le reste du code de BaseR utilise labelled::, survey::, srvyr::
    RecodeR = "tidyverse",
    CondR   = "tidyverse",
    TabR    = c("tidyverse", "gtsummary"),
    RegR    = c("tidyverse", "gtsummary", "ggstats", "car", "guideR"),
    GeomR   = c("tidyverse", "FactoMineR", "factoextra", "GDAtools", "explor"),
    ClassR  = c("tidyverse", "FactoMineR", "GDAtools", "guideR", "gtsummary", "survey"),
    stop("Application inconnue : ", fonction)
  )
  if (fonction != "BaseR") {
    # données pondérées : l'objet passé, ou un design présent dans l'environnement
    types <- if (!is.null(objet)) {
      tryCatch(type_source(objet), error = function(e) "df")
    } else {
      vapply(objets_dispo(), function(o) type_source(get(o, envir = .GlobalEnv)), character(1))
    }
    if (any(types %in% c("survey", "srvyr"))) p <- c(p, "survey")
    if (any(types == "srvyr")) p <- c(p, "srvyr")
  }
  unique(p)
}

#' État des packages : installé ? déjà chargé ?
#' @noRd
etat_packages <- function(pkgs) {
  data.frame(
    package = pkgs,
    installe = vapply(pkgs, function(p) nzchar(system.file(package = p)), logical(1)),
    charge = paste0("package:", pkgs) %in% search(),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' Identifiant de la case à cocher d'un package
#' @noRd
id_package <- function(p) paste0("pkg_", make.names(p))

#' Contenu de la page « 0. Packages »
#'
#' La page est construite une seule fois, au lancement : l'état des packages
#' (chargé ou non) est celui du moment où l'application s'ouvre.
#' @noRd
ui_packages <- function(pkgs) {
  et <- etat_packages(pkgs)
  lignes <- lapply(seq_len(nrow(et)), function(i) {
    p <- et$package[i]
    role <- if (p %in% names(PACKAGES_ROLES)) PACKAGES_ROLES[[p]] else ""
    if (!et$installe[i]) {
      shiny::div(
        class = "pkg-ligne pkg-absent",
        shiny::icon("triangle-exclamation"), shiny::strong(p), " n'est pas installé. ",
        "Pour l'installer, fermez la fenêtre et lancez : ",
        shiny::code(sprintf('install.packages("%s")', p)),
        shiny::div(class = "pkg-role", role)
      )
    } else {
      shiny::div(
        class = "pkg-ligne",
        shiny::checkboxInput(
          id_package(p),
          shiny::tagList(shiny::strong(p), if (et$charge[i]) shiny::span(class = "pkg-etat", " (déjà chargé)")),
          value = !et$charge[i]
        ),
        shiny::div(class = "pkg-role", role)
      )
    }
  })
  shiny::tagList(
    shiny::tags$style(shiny::HTML("
      .pkg-ligne { border-bottom: 1px solid #eee; padding: 4px 0 6px 0; }
      .pkg-ligne .checkbox, .pkg-ligne .form-group { margin: 0; }
      .pkg-role { color: #666; font-size: 0.85em; margin-left: 20px; }
      .pkg-etat { color: #2c7fb8; font-weight: normal; }
      .pkg-absent { color: #b30000; }
    ")),
    shiny::h4("Voulez-vous charger les packages nécessaires à la fonction ?"),
    shiny::p(shiny::em(
      "Les packages qui ne sont pas encore chargés sont cochés automatiquement. ",
      "En cliquant sur Terminé, les packages cochés sont chargés, et les lignes library() ",
      "correspondantes sont ajoutées en tête du code : votre script restera complet."
    )),
    lignes
  )
}

#' Les packages cochés (et installés)
#' @noRd
packages_choisis <- function(input, pkgs) {
  pkgs[vapply(pkgs, function(p) isTRUE(input[[id_package(p)]]), logical(1))]
}

#' Bloc de code qui charge les packages
#' @noRd
code_packages <- function(pkgs) {
  if (length(pkgs) == 0) return("")
  paste(c("## Packages nécessaires", paste0("library(", pkgs, ")")), collapse = "\n")
}

#' Ajouter le chargement des packages en tête du code
#'
#' Les lignes library() déjà présentes dans le code pour ces packages sont
#' retirées, pour ne pas les écrire deux fois.
#' @noRd
fusionner_code <- function(txt, pkgs) {
  if (length(pkgs) == 0) return(txt)
  lignes <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  doublons <- trimws(lignes) %in% paste0("library(", pkgs, ")")
  paste(c(code_packages(pkgs), "", lignes[!doublons]), collapse = "\n")
}

#' Charger les packages (sans bloquer en cas d'erreur)
#'
#' Le chargement passe par du code exécuté dans l'environnement global, comme
#' si l'utilisateur avait tapé library() dans la console.
#' @noRd
charger_packages <- function(pkgs) {
  for (p in pkgs) {
    if (paste0("package:", p) %in% search()) next
    tryCatch(
      suppressPackageStartupMessages(eval(parse(text = sprintf("library(%s)", p)), envir = .GlobalEnv)),
      error = function(e) message("Le package ", p, " n'a pas pu être chargé : ", conditionMessage(e))
    )
  }
  invisible(pkgs)
}

#' Onglet « 0. Packages » d'une application
#' @noRd
onglet_packages <- function(pkgs, titre = "0. Packages", avant = NULL) {
  miniUI::miniTabPanel(
    titre, icon = shiny::icon("box-open"),
    miniUI::miniContentPanel(avant, ui_packages(pkgs))
  )
}
