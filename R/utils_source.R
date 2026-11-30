# ---------------------------------------------------------------------------
# utils_source.R : fonctions communes aux applications de EasyR
#
# RecodeR(), RegR() et GeomR() acceptent indifféremment :
#   - une base de données (data frame ou tibble) ;
#   - un design pondéré créé avec survey::svydesign() ;
#   - un design créé avec srvyr (as_survey_design(), as_survey()).
# Ces fonctions reconnaissent le type d'objet et en extraient les données
# et les poids, pour que le reste du code n'ait pas à s'en soucier.
# ---------------------------------------------------------------------------

#' Type d'objet : "df", "survey" ou "srvyr"
#' @noRd
type_source <- function(obj) {
  if (inherits(obj, "tbl_svy")) return("srvyr")
  if (inherits(obj, "survey.design")) return("survey")
  if (is.data.frame(obj)) return("df")
  stop("L'objet doit être une base de données (data frame) ou un design pondéré (survey ou srvyr).")
}

#' Les données (data frame) contenues dans l'objet
#' @noRd
donnees_source <- function(obj) {
  if (type_source(obj) == "df") obj else obj$variables
}

#' Les objets utilisables présents dans l'environnement global
#' @noRd
objets_dispo <- function(designs = TRUE) {
  objs <- ls(envir = .GlobalEnv)
  ok <- vapply(objs, function(o) {
    x <- get(o, envir = .GlobalEnv)
    is.data.frame(x) || (designs && inherits(x, "survey.design"))
  }, logical(1))
  objs[ok]
}

#' Libellé lisible du type d'objet
#' @noRd
libelle_source <- function(type) {
  switch(type,
    df = "une base de données (data frame)",
    survey = "un design pondéré (survey)",
    srvyr = "un design pondéré (srvyr)"
  )
}

#' Choix pour une liste de variables : « nom — intitulé »
#' @noRd
choix_variables <- function(df, vars = names(df)) {
  labs <- vapply(df[vars], var_label_or_empty, character(1))
  stats::setNames(vars, ifelse(labs == "", vars, paste0(vars, " — ", labs)))
}

#' Une variable est-elle « catégorielle » (au sens de l'analyse) ?
#' @noRd
est_categorielle <- function(x, seuil = 12) {
  if (!is.null(attr(x, "labels", exact = TRUE))) return(TRUE)
  if (is.factor(x) || is.character(x) || is.logical(x)) return(TRUE)
  is.numeric(x) && length(unique(x[!is.na(x)])) <= seuil
}

#' Modalités d'une variable, telles qu'elles apparaîtront après conversion en facteur
#' @noRd
modalites <- function(x) {
  if (!is.null(attr(x, "labels", exact = TRUE)) && requireNamespace("labelled", quietly = TRUE)) {
    return(levels(labelled::to_factor(x)))
  }
  if (is.factor(x)) return(levels(x))
  as.character(sort(unique(x[!is.na(x)])))
}

#' Insérer le code dans le script (ou l'afficher dans la console)
#' @noRd
inserer_code <- function(txt) {
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::insertText(paste0(txt, "\n"))
  } else {
    cat(txt, "\n")
  }
}

#' Exécuter le code dans l'environnement global, sans bloquer en cas d'erreur
#' @noRd
executer_code <- function(txt) {
  tryCatch(
    {
      eval(parse(text = txt), envir = .GlobalEnv)
      TRUE
    },
    error = function(e) {
      message("Le code a été inséré, mais son exécution a échoué : ", conditionMessage(e))
      FALSE
    }
  )
}

#' Fenêtre d'affichage : dans RStudio, une fenêtre ; sinon, le navigateur
#' @noRd
viewer_pcf <- function(titre, largeur = 1100, hauteur = 800) {
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    shiny::dialogViewer(titre, width = largeur, height = hauteur)
  } else {
    shiny::browserViewer()
  }
}

#' Vecteur R écrit en texte : c("a", "b")
#' @noRd
vec_txt <- function(x, quotes = TRUE) {
  if (quotes) x <- paste0('"', gsub('"', '\\\\"', x), '"')
  paste0("c(", paste(x, collapse = ", "), ")")
}
