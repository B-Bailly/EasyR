# ---------------------------------------------------------------------------
# RecodeR_code.R : écrire le code de recodage
#
# Chaque variable à recoder est décrite par une « spécification » (une liste).
# recode_expr() transforme une spécification en code R (la partie à droite
# de la flèche), et recode_code() assemble le code de toutes les variables,
# en l'adaptant au type d'objet (base de données, design survey ou srvyr).
#
# Exemple, à tester dans la console :
#   spec <- list(
#     var = "b2", new_name = "freqjv", mode = "modalites", depart = "character",
#     correspondances = c("1" = "Tous les jours", "2" = "Souvent", "3" = "Souvent",
#                         "7" = "", "8" = ""),
#     na_level = "Ne joue pas", ordre = NULL
#   )
#   cat(recode_code("d", "df", list(spec)))
# ---------------------------------------------------------------------------

#' Code de recodage d'une variable (partie droite de l'assignation)
#'
#' @param spec la spécification de recodage
#' @param x le nom de la variable de départ tel qu'il doit apparaître dans le code
#' @return du texte, ou NULL si rien n'est à faire
#' @noRd
recode_expr <- function(spec, x = bt(spec$var)) {
  etapes <- character(0)

  if (spec$mode == "modalites") {
    depart <- switch(spec$depart,
      labelled = "labelled::to_factor()",
      factor = NULL,
      "as.character()"
    )
    etapes <- c(etapes, depart)

    corr <- spec$correspondances
    lignes <- character(0)
    if (length(corr) > 0) {
      for (ancien in names(corr)) {
        nouveau <- corr[[ancien]]
        if (identical(nouveau, ancien)) next
        if (!nzchar(nouveau)) {
          lignes <- c(lignes, sprintf('    NULL = "%s"', ancien))
        } else {
          lignes <- c(lignes, sprintf('    "%s" = "%s"', nouveau, ancien))
        }
      }
    }
    if (length(lignes) > 0) {
      etapes <- c(etapes, paste0("fct_recode(\n", paste(lignes, collapse = ",\n"), "\n  )"))
    }
    if (!is.null(spec$na_level) && nzchar(spec$na_level)) {
      etapes <- c(etapes, sprintf('fct_na_value_to_level("%s")', spec$na_level))
    }
    if (length(spec$ordre) > 0) {
      etapes <- c(etapes, sprintf("fct_relevel(%s)", vec_txt(spec$ordre)))
    }
    # si rien n'a transformé la variable en facteur, on le fait
    if (!any(grepl("^(fct_|labelled::to_factor)", etapes))) {
      etapes <- c(etapes, "as.factor()")
    }
  } else if (spec$mode == "classes") {
    if (length(spec$bornes) < 2) return(NULL)
    args <- c(
      sprintf("breaks = %s", vec_txt(format(spec$bornes, scientific = FALSE, trim = TRUE), quotes = FALSE)),
      sprintf("include.lowest = %s", isTRUE(spec$include_lowest)),
      sprintf("right = %s", isTRUE(spec$right))
    )
    if (length(spec$etiquettes) > 0) {
      args <- c(args, sprintf("labels = %s", vec_txt(spec$etiquettes)))
    }
    etapes <- c(etapes, paste0("cut(\n    ", paste(args, collapse = ",\n    "), "\n  )"))
  } else if (spec$mode == "format") {
    code <- code_conversion("X__", spec$cible, spec$classe, isTRUE(spec$labelled))
    if (is.null(code)) return(NULL)
    return(sub("X__", x, code, fixed = TRUE))
  } else {
    return(NULL)
  }

  if (length(etapes) == 0) return(NULL)
  paste0(x, " |>\n  ", paste(etapes, collapse = " |>\n  "))
}

#' Assembler le code de recodage de plusieurs variables
#'
#' @param objet_name nom de l'objet (base ou design)
#' @param type "df", "survey" ou "srvyr"
#' @param specs liste de spécifications
#' @return du texte
#' @export
recode_code <- function(objet_name, type = c("df", "survey", "srvyr"), specs) {
  type <- match.arg(type)
  o <- bt(objet_name)
  morceaux <- list()
  for (s in specs) {
    x <- if (type == "df") paste0(o, "$", bt(s$var)) else bt(s$var)
    e <- recode_expr(s, x = x)
    if (is.null(e)) next
    nouveau <- if (nzchar(trimws(s$new_name))) trimws(s$new_name) else s$var
    morceaux[[length(morceaux) + 1]] <- list(var = s$var, nouveau = nouveau, expr = e)
  }
  if (length(morceaux) == 0) return("# Aucun recodage défini pour l'instant.")

  entete <- "## Recodages créés avec RecodeR() (nécessite library(tidyverse))"

  if (type == "df") {
    blocs <- vapply(morceaux, function(m) {
      paste0(
        sprintf("## Recodage de %s$%s en %s$%s\n", o, m$var, o, m$nouveau),
        sprintf("%s$%s <- %s\n", o, bt(m$nouveau), m$expr),
        sprintf("table(%s$%s, useNA = \"ifany\")", o, bt(m$nouveau))
      )
    }, character(1))
    return(paste(c(entete, blocs), collapse = "\n\n"))
  }

  # Pour un design, chaque recodage devient « nouveau = expression »
  indent <- if (type == "survey") "  " else "    "
  affect <- vapply(morceaux, function(m) {
    paste0(indent, bt(m$nouveau), " = ", gsub("\n", paste0("\n", indent), m$expr, fixed = TRUE))
  }, character(1))

  if (type == "survey") {
    paste0(
      entete, "\n",
      "## Sur un design survey, update() crée ou modifie des variables du design\n",
      sprintf("%s <- update(\n  %s,\n%s\n)", o, o, paste(affect, collapse = ",\n"))
    )
  } else {
    paste0(
      entete, "\n",
      "## Sur un design srvyr, on utilise mutate() comme sur une base de données\n",
      sprintf("%s <- %s |>\n  mutate(\n%s\n  )", o, o, paste(affect, collapse = ",\n"))
    )
  }
}

#' Appliquer une spécification à une colonne, pour l'aperçu
#'
#' On exécute le code généré lui-même (et pas un calcul à part) : l'aperçu
#' montre donc exactement ce que donnera le code.
#' @noRd
recode_apercu <- function(spec, x) {
  e <- recode_expr(spec, x = ".x")
  if (is.null(e)) return(NULL)
  env_parent <- if (requireNamespace("forcats", quietly = TRUE)) asNamespace("forcats") else baseenv()
  tryCatch(
    eval(parse(text = e), envir = list(.x = x), enclos = env_parent),
    error = function(err) structure(conditionMessage(err), class = "erreur_apercu")
  )
}
