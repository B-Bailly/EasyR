# ---------------------------------------------------------------------------
# RegR_code.R : écrire le code d'une régression, avec les fonctions du cours
#
#   - base de données : lm() (linéaire) ou glm() (logistique), avec une
#     variable de pondération facultative ;
#   - design pondéré : svyglm(), famille gaussian() ou quasibinomial ;
#   - puis tbl_regression(), ggcoef_model(), car::vif(), step() ou
#     guideR::step_with_na().
#
# Exemple, à tester dans la console :
#   cat(regr_code_texte(regr_code(
#     objet_name = "d", type = "df", y = "photo", xs = c("sexe", "agec"),
#     famille = "logistique", y_ref = "Non",
#     cat_x = c(sexe = TRUE, agec = TRUE), refs = c(sexe = "Homme", agec = "15-29 ans"),
#     depart = c(photo = "factor", sexe = "factor", agec = "factor"), poids = "pond"
#   )))
# ---------------------------------------------------------------------------

#' Transformation d'une variable en facteur avec une modalité de référence
#' @noRd
code_relevel <- function(x, ref, depart) {
  base <- switch(depart,
    labelled = sprintf("labelled::to_factor(%s)", x),
    factor = x,
    sprintf("as.factor(%s)", x)
  )
  sprintf('fct_relevel(%s, "%s")', base, ref)
}

#' Générer le code d'une régression, par sections
#'
#' @param objet_name nom de la base ou du design
#' @param type "df", "survey" ou "srvyr"
#' @param y variable à expliquer
#' @param xs variables explicatives
#' @param famille "lineaire" ou "logistique"
#' @param y_ref modalité de référence de y (régression logistique) : on
#'   modélise la probabilité de l'autre modalité
#' @param cat_x vecteur logique nommé : chaque x est-elle traitée comme catégorielle ?
#' @param refs vecteur nommé : modalité de référence de chaque x catégorielle
#' @param depart vecteur nommé : "labelled", "factor" ou "autre", pour y et les x
#' @param poids variable de pondération (base de données seulement), ou NULL
#' @param na_presents y a-t-il des NA dans les variables du modèle ?
#' @param options vecteur logique nommé : bivarie, vif, step, graphique
#' @param mod_name nom de l'objet modèle
#' @return une liste nommée de morceaux de code
#' @export
regr_code <- function(objet_name, type = c("df", "survey", "srvyr"), y, xs,
                      famille = c("lineaire", "logistique"), y_ref = NULL,
                      cat_x = NULL, refs = NULL, depart = NULL, poids = NULL,
                      na_presents = TRUE,
                      options = c(bivarie = TRUE, vif = TRUE, step = TRUE, graphique = TRUE),
                      mod_name = "mod") {
  type <- match.arg(type)
  famille <- match.arg(famille)
  if (identical(poids, "")) poids <- NULL
  o <- bt(objet_name)
  m <- bt(mod_name)
  logit <- famille == "logistique"
  dep <- function(v) if (!is.null(depart) && !is.na(depart[v])) depart[[v]] else "autre"
  x_cat <- xs[vapply(xs, function(v) isTRUE(cat_x[v]), logical(1))]
  x_cont <- setdiff(xs, x_cat)

  sections <- list()

  # --- packages
  libs <- c("library(gtsummary)", "library(ggstats)")
  if (isTRUE(options[["vif"]])) libs <- c(libs, "library(car)")
  if (type != "df") libs <- c(libs, "library(survey)")
  if (type == "srvyr") libs <- c(libs, "library(srvyr)")
  if (isTRUE(options[["step"]]) && (type != "df" || na_presents)) libs <- c(libs, "library(guideR)")
  sections$packages <- paste(c(
    "## Régression créée avec RegR() (nécessite library(tidyverse))",
    libs,
    'theme_gtsummary_language(language = "fr", decimal.mark = ",", big.mark = " ")'
  ), collapse = "\n")

  # --- préparation : modalités de référence
  prep <- list() # pour chaque variable : sa modalité de référence
  if (logit && !is.null(y_ref)) prep[[y]] <- y_ref
  for (v in x_cat) if (!is.null(refs) && !is.na(refs[v])) prep[[v]] <- refs[[v]]
  if (length(prep) > 0) {
    titre <- "## Modalités de référence (la première modalité de chaque facteur)"
    if (type == "df") {
      lignes <- vapply(names(prep), function(v) {
        xv <- paste0(o, "$", bt(v))
        sprintf("%s <- %s", xv, code_relevel(xv, prep[[v]], dep(v)))
      }, character(1))
      sections$preparation <- paste(c(titre, lignes), collapse = "\n")
    } else {
      ind <- if (type == "survey") "  " else "    "
      lignes <- vapply(names(prep), function(v) {
        sprintf("%s%s = %s", ind, bt(v), code_relevel(bt(v), prep[[v]], dep(v)))
      }, character(1))
      sections$preparation <- if (type == "survey") {
        paste0(titre, "\n", sprintf("%s <- update(\n  %s,\n%s\n)", o, o, paste(lignes, collapse = ",\n")))
      } else {
        paste0(titre, "\n", sprintf("%s <- %s |>\n  mutate(\n%s\n  )", o, o, paste(lignes, collapse = ",\n")))
      }
    }
  }

  # --- analyse bivariée préalable
  if (isTRUE(options[["bivarie"]]) && length(xs) > 0) {
    b <- "## Analyse bivariée préalable : chaque variable explicative croisée avec la variable à expliquer"
    if (logit) {
      fn <- if (type == "df") "tbl_summary" else "tbl_svysummary"
      b <- c(b, sprintf(
        '%s |>\n  %s(\n    by = %s,\n    include = %s,\n    percent = "row",\n    statistic = all_categorical() ~ "{p} %%",\n    digits = all_categorical() ~ 1,\n    missing = "no"\n  ) |>\n  add_p()',
        o, fn, bt(y), vec_txt(bt(xs), quotes = FALSE)
      ))
    } else {
      if (length(x_cat) > 0) {
        if (type == "df") {
          b <- c(b, sprintf("%s |>\n  tbl_continuous(variable = %s, include = %s) |>\n  add_p()",
                            o, bt(y), vec_txt(bt(x_cat), quotes = FALSE)))
        } else {
          b <- c(b, vapply(x_cat, function(v) sprintf("svyby(~%s, ~%s, %s, svymean, na.rm = TRUE)", bt(y), bt(v), o), character(1)))
        }
      }
      for (v in x_cont) {
        b <- c(b, if (type == "df") {
          sprintf('cor(%s$%s, %s$%s, use = "complete.obs")', o, bt(y), o, bt(v))
        } else {
          sprintf("svyplot(~%s + %s, %s) # nuage de points pondéré", bt(v), bt(y), o)
        })
      }
    }
    sections$bivarie <- paste(b, collapse = "\n\n")
  }

  # --- le modèle
  formule <- paste(bt(y), "~", paste(bt(xs), collapse = " + "))
  if (type == "df") {
    if (logit) {
      fam <- if (is.null(poids)) "binomial" else "quasibinomial"
      # poids divisés par leur moyenne : avec des poids de l'ordre de plusieurs milliers,
      # glm() ne converge pas (odds ratios à 0 ou Inf) ; les estimations sont inchangées
      appel <- sprintf("glm(\n  %s,\n  data = %s,\n  family = %s%s\n)", formule, o, fam,
                       if (!is.null(poids)) sprintf(",\n  weights = %s / mean(%s)", bt(poids), bt(poids)) else "")
    } else {
      appel <- sprintf("lm(\n  %s,\n  data = %s%s\n)", formule, o,
                       if (!is.null(poids)) sprintf(",\n  weights = %s", bt(poids)) else "")
    }
  } else {
    appel <- sprintf("svyglm(\n  %s,\n  design = %s,\n  family = %s\n)", formule, o,
                     if (logit) "quasibinomial" else "gaussian()")
  }
  sections$modele <- paste0("## Le modèle\n", m, " <- ", appel)

  # --- tableau des résultats
  arg_tbl <- if (logit) "exponentiate = TRUE" else "intercept = TRUE"
  sections$tableau <- paste0(
    "## Les résultats", if (logit) " (odds ratios)" else " (coefficients)", "\n",
    sprintf("tab_%s <- %s |>\n  tbl_regression(%s) |>\n  bold_labels()\ntab_%s", mod_name, m, arg_tbl, mod_name)
  )

  if (isTRUE(options[["graphique"]])) {
    sections$graphique <- paste0("## Visualisation des coefficients\n",
                                 sprintf("ggcoef_model(%s%s)", m, if (logit) ", exponentiate = TRUE" else ""))
  }
  if (isTRUE(options[["vif"]]) && length(xs) > 1) {
    sections$vif <- paste0("## Multicolinéarité : on lit la dernière colonne, GVIF^(1/(2*Df)) ; au-delà de 2,2 environ, il y a un problème\n",
                           sprintf("vif(%s)", m))
  }
  if (isTRUE(options[["step"]]) && length(xs) > 1) {
    st <- if (type == "df" && !na_presents) {
      sprintf("%s_r <- step(%s)", mod_name, m)
    } else if (type == "df") {
      sprintf("%s_r <- step_with_na(%s) # step() échoue quand des variables ont des NA", mod_name, m)
    } else if (type == "survey") {
      sprintf("%s_r <- step_with_na(%s, design = srvyr::as_survey(%s))", mod_name, m, o)
    } else {
      sprintf("%s_r <- step_with_na(%s, design = %s)", mod_name, m, o)
    }
    sections$reduction <- paste0(
      "## Réduction du modèle (sélection pas à pas selon l'AIC)\n", st, "\n",
      sprintf("%s_r |>\n  tbl_regression(%s) |>\n  bold_labels()", mod_name, arg_tbl)
    )
  }
  sections
}

#' Assembler les sections en un seul texte
#' @noRd
regr_code_texte <- function(sections) paste(unlist(sections), collapse = "\n\n")
