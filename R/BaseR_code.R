# ---------------------------------------------------------------------------
# BaseR_code.R : écrire le code R à partir des choix de l'utilisateur
#
# C'est le cœur de BaseR() : une fonction ordinaire, sans shiny, qui prend
# des choix et renvoie du texte (le code). On peut la tester dans la console :
#
#   cat(BaseR_code(
#     data_name = "d",
#     vars = c("age", "sexe", "b2"),
#     formats = c(sexe = "factor", b2 = "factor"),
#     new_names = c(b2 = "freqjv"),
#     sortie = "survey", poids = "pond"
#   ))
# ---------------------------------------------------------------------------

#' Entourer de backticks les noms qui ne sont pas des noms R valides
#' (accents, espaces...)
#' @noRd
bt <- function(x) {
  ok <- make.names(x) == x
  ifelse(ok, x, paste0("`", x, "`"))
}

#' Code de conversion d'une variable vers un format
#' @noRd
code_conversion <- function(var, format, classe = "numeric", labelled = FALSE) {
  v <- bt(var)
  switch(
    format,
    garder = NULL,
    numeric = if (classe == "factor") {
      sprintf("as.numeric(as.character(%s))", v) # sinon on obtient les numéros des niveaux
    } else {
      sprintf("as.numeric(%s)", v)
    },
    factor = if (labelled) sprintf("labelled::to_factor(%s)", v) else sprintf("as.factor(%s)", v),
    character = if (labelled) sprintf("as.character(labelled::to_factor(%s))", v) else sprintf("as.character(%s)", v),
    NULL
  )
}

#' Couper une longue liste de noms en plusieurs lignes
#' @noRd
lignes_de_noms <- function(noms, par_ligne = 6, indent = "    ") {
  groupes <- split(noms, ceiling(seq_along(noms) / par_ligne))
  paste0(indent, vapply(groupes, paste, character(1), collapse = ", "), collapse = ",\n")
}

#' Générer le code de création de la base (ou du design)
#'
#' @param data_name nom de la base de départ (texte)
#' @param vars variables sélectionnées (vecteur de noms)
#' @param formats vecteur nommé : pour chaque variable, "garder", "numeric",
#'   "factor" ou "character"
#' @param classes vecteur nommé : format actuel de chaque variable
#' @param labelled vecteur logique nommé : la variable a-t-elle des étiquettes de valeurs ?
#' @param new_names vecteur nommé : nouveau nom de chaque variable
#' @param sortie "df" (data frame), "survey" (design survey) ou "srvyr" (design srvyr)
#' @param poids nom de la variable de pondération (si sortie != "df")
#' @param strates nom d'une variable de strates (facultatif)
#' @param out_name nom de la nouvelle base
#' @param design_name nom du design
#' @return une chaîne de caractères contenant le code
#' @export
BaseR_code <- function(data_name, vars, formats = NULL, classes = NULL, labelled = NULL,
                       new_names = NULL, sortie = c("df", "survey", "srvyr"),
                       poids = NULL, strates = NULL,
                       out_name = "d2", design_name = "dw") {
  sortie <- match.arg(sortie)
  if (length(vars) == 0) return("# Sélectionnez au moins une variable.")
  if (identical(poids, "")) poids <- NULL
  if (identical(strates, "")) strates <- NULL

  # 1. la sélection (on ajoute la pondération et les strates si besoin)
  a_garder <- vars
  if (sortie != "df") a_garder <- unique(c(a_garder, poids, strates))

  etapes <- c(sprintf("  select(\n%s\n  )", lignes_de_noms(bt(a_garder))))

  # 2. les conversions de format
  conv <- character(0)
  for (v in vars) {
    f <- if (!is.null(formats) && !is.na(formats[v])) formats[[v]] else "garder"
    cl <- if (!is.null(classes) && !is.na(classes[v])) classes[[v]] else "numeric"
    lab <- if (!is.null(labelled) && !is.na(labelled[v])) labelled[[v]] else FALSE
    code <- code_conversion(v, f, cl, lab)
    if (!is.null(code)) conv <- c(conv, sprintf("    %s = %s", bt(v), code))
  }
  if (length(conv) > 0) {
    etapes <- c(etapes, sprintf("  mutate(\n%s\n  )", paste(conv, collapse = ",\n")))
  }

  # 3. les renommages (nouveau = ancien)
  ren <- character(0)
  if (!is.null(new_names)) {
    for (v in names(new_names)) {
      nv <- trimws(new_names[[v]])
      if (nzchar(nv) && nv != v) ren <- c(ren, sprintf("    %s = %s", bt(nv), bt(v)))
    }
  }
  if (length(ren) > 0) {
    etapes <- c(etapes, sprintf("  rename(\n%s\n  )", paste(ren, collapse = ",\n")))
  }

  code <- c(
    "## Base de travail créée avec BaseR() (nécessite library(tidyverse))",
    sprintf("%s <- %s |>", bt(out_name), bt(data_name)),
    paste(etapes, collapse = " |>\n")
  )

  # 4. le design pondéré
  if (sortie != "df") {
    nom_final <- function(v) {
      if (!is.null(new_names) && v %in% names(new_names) && nzchar(trimws(new_names[[v]]))) trimws(new_names[[v]]) else v
    }
    if (is.null(poids)) {
      code <- c(code, "", "# Choisissez la variable de pondération pour créer le design.")
    } else {
      p <- bt(nom_final(poids))
      s <- if (!is.null(strates)) bt(nom_final(strates)) else NULL
      if (sortie == "survey") {
        code <- c(
          code, "",
          "## Design pondéré (survey)",
          sprintf(
            "%s <- survey::svydesign(ids = ~1, data = %s, weights = ~%s%s)",
            bt(design_name), bt(out_name), p,
            if (!is.null(s)) sprintf(", strata = ~%s", s) else ""
          )
        )
      } else {
        code <- c(
          code, "",
          "## Design pondéré (srvyr, compatible avec la syntaxe du tidyverse)",
          sprintf(
            "%s <- %s |>\n  srvyr::as_survey_design(weights = %s%s)",
            bt(design_name), bt(out_name), p,
            if (!is.null(s)) sprintf(", strata = %s", s) else ""
          )
        )
      }
    }
  }
  paste(code, collapse = "\n")
}
