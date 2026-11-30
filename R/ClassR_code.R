# ---------------------------------------------------------------------------
# ClassR_code.R : écrire le code d'une classification ascendante hiérarchique
#
# Reprend la démarche du cours 12 :
#   1. une ACM préparatoire (ou des variables quantitatives directement) ;
#   2. la matrice des distances sur les coordonnées des premiers axes ;
#   3. hclust(..., "ward.D2"), le dendrogramme, plot_inertia_from_tree() ;
#   4. le découpage en classes (cutree, rect.hclust), les classes sur le plan
#      de l'ACM (ggadd_chulls) ;
#   5. le tableau croisé classes × variables (tbl_summary ou tbl_svysummary).
# ---------------------------------------------------------------------------

#' Générer le code d'une CAH, par sections
#'
#' @param objet_name nom de la base ou du design
#' @param type "df", "survey" ou "srvyr"
#' @param base "acm" (coordonnées d'une ACM, comme dans le cours) ou "quanti"
#' @param actives variables actives de l'ACM, ou variables quantitatives
#' @param sups variables supplémentaires (décrites dans le tableau des classes)
#' @param n_axes nombre d'axes de l'ACM utilisés pour la CAH
#' @param centrer_reduire base "quanti" : centrer et réduire les variables
#' @param k nombre de classes
#' @param poids variable de pondération (base de données seulement), ou NULL
#' @param labelled_present y a-t-il des variables étiquetées ?
#' @return une liste nommée de morceaux de code
#' @export
classr_code <- function(objet_name, type = c("df", "survey", "srvyr"), base = c("acm", "quanti"),
                        actives, sups = NULL, n_axes = 2, centrer_reduire = TRUE, k = 3,
                        poids = NULL, labelled_present = FALSE) {
  type <- match.arg(type)
  base <- match.arg(base)
  if (identical(poids, "")) poids <- NULL
  o <- bt(objet_name)
  s <- list()
  pondere <- type != "df" || !is.null(poids)
  col_poids <- if (type != "df") ".poids" else if (!is.null(poids)) bt(poids) else NULL
  depart <- if (type == "df") o else sprintf("%s$variables |>\n  mutate(.poids = weights(%s))", o, o)

  libs <- c("library(FactoMineR)", "library(GDAtools)", "library(guideR)", "library(gtsummary)")
  if (pondere) libs <- c(libs, "library(survey)")
  s$packages <- paste(c(
    "## Classification ascendante hiérarchique créée avec ClassR() (nécessite library(tidyverse))",
    libs,
    'theme_gtsummary_language(language = "fr", decimal.mark = ",", big.mark = " ")'
  ), collapse = "\n")

  # --- préparation
  vars <- if (base == "acm") c(bt(sups), bt(actives), col_poids) else c(bt(actives), bt(sups), col_poids)
  prep <- c(
    "## Préparation de la base",
    sprintf("dcah <- %s |>\n  select(\n%s\n  ) |>\n  drop_na()", depart, lignes_de_noms(vars, par_ligne = 5))
  )
  if (labelled_present && base == "acm") prep <- c(prep, "dcah <- labelled::unlabelled(dcah) # les variables étiquetées deviennent des facteurs")
  if (base == "acm") {
    prep <- c(prep, sprintf("dcah <- dcah |> mutate(across(%s, as.factor))",
                            vec_txt(bt(c(sups, actives)), quotes = FALSE)))
    n_sup <- length(sups)
    acm <- sprintf("acm <- MCA(\n  dcah%s,\n  %s%sgraph = FALSE\n)",
                   if (pondere) sprintf(" |> select(-%s)", col_poids) else "",
                   if (n_sup > 0) sprintf("quali.sup = 1:%d,\n  ", n_sup) else "",
                   if (pondere) sprintf("row.w = dcah$%s,\n  ", col_poids) else "")
    s$preparation <- paste(c(prep, "", "## ACM préparatoire", acm), collapse = "\n")
    s$distance <- paste(c(
      sprintf("## Matrice des distances sur les coordonnées des individus sur les %d premiers axes de l'ACM", n_axes),
      sprintf("dist_cah <- dist(acm$ind$coord[, 1:%d])", n_axes)
    ), collapse = "\n")
  } else {
    if (labelled_present && length(sups) > 0) {
      prep <- c(prep, sprintf("dcah <- dcah |> mutate(across(%s, labelled::to_factor))", vec_txt(bt(sups), quotes = FALSE)))
    }
    s$preparation <- paste(prep, collapse = "\n")
    mat <- sprintf("dcah |>\n  select(%s) |>\n  mutate(across(everything(), as.numeric))", paste(bt(actives), collapse = ", "))
    if (centrer_reduire) mat <- paste0(mat, " |>\n  scale() # centrer et réduire : chaque variable pèse autant")
    s$distance <- paste(c(
      "## Matrice des distances sur les variables quantitatives",
      sprintf("dist_cah <- dist(\n  %s\n)", gsub("\n", "\n  ", mat, fixed = TRUE))
    ), collapse = "\n")
  }

  s$cah <- paste(c(
    "## La CAH (méthode de Ward)",
    'cah <- hclust(dist_cah, "ward.D2")',
    "",
    "## Le dendrogramme",
    'plot(cah, labels = FALSE, main = "Dendrogramme (méthode de Ward)", xlab = "", sub = "")',
    "",
    "## La perte d'inertie selon le nombre de classes : on coupe avant une forte perte",
    "plot_inertia_from_tree(cah)"
  ), collapse = "\n")

  cl <- c(
    sprintf("## Découpage en %d classes", k),
    'plot(cah, labels = FALSE, main = "Dendrogramme (méthode de Ward)", xlab = "", sub = "")',
    sprintf("rect.hclust(cah, k = %d, border = 2:%d)", k, k + 1),
    sprintf("dcah$classe <- factor(cutree(cah, %d))", k),
    "table(dcah$classe)"
  )
  if (base == "acm") {
    cl <- c(cl, "", "## Les classes sur le premier plan de l'ACM",
            'p <- ggcloud_indiv(acm, col = "lightgrey")',
            "ggadd_chulls(p, acm, dcah$classe)")
  }
  s$classes <- paste(cl, collapse = "\n")

  inc <- vec_txt(bt(c(actives, sups)), quotes = FALSE)
  if (pondere) {
    s$tableau <- paste(c(
      "## Description des classes (pondérée)",
      sprintf("dw_cah <- svydesign(ids = ~1, data = dcah, weights = ~%s)", col_poids),
      sprintf('dw_cah |>\n  tbl_svysummary(\n    by = classe,\n    include = %s,\n    missing = "no",\n    statistic = list(all_categorical() ~ "{p} %% ({n_unweighted})", all_continuous() ~ "{mean} ({median})"),\n    digits = list(all_categorical() ~ c(1, 0), all_continuous() ~ c(1, 0))\n  ) |>\n  modify_header(all_stat_cols() ~ "**Classe {level}** ({n_unweighted} obs.)") |>\n  add_overall(col_label = "**Ensemble**") |>\n  bold_labels()', inc)
    ), collapse = "\n")
  } else {
    s$tableau <- paste(c(
      "## Description des classes",
      sprintf('dcah |>\n  tbl_summary(\n    by = classe,\n    include = %s,\n    missing = "no",\n    statistic = list(all_categorical() ~ "{p} %% ({n})", all_continuous() ~ "{mean} ({median})"),\n    digits = list(all_categorical() ~ c(1, 0), all_continuous() ~ c(1, 0))\n  ) |>\n  modify_header(all_stat_cols() ~ "**Classe {level}** ({n} obs.)") |>\n  add_overall(col_label = "**Ensemble**") |>\n  bold_labels()', inc)
    ), collapse = "\n")
  }
  s
}

#' @noRd
classr_code_texte <- function(sections) paste(unlist(sections), collapse = "\n\n")
