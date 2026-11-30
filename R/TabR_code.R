# ---------------------------------------------------------------------------
# TabR_code.R : écrire le code d'un tableau gtsummary et de ses exports
#
#   - base de données : tbl_summary() ; design pondéré : tbl_svysummary() ;
#   - titres, sous-titre, lecture, champ, source : ajoutés au moment du rendu
#     (gt pour l'aperçu, le html, le png et le pdf ; flextable pour Word ;
#     huxtable pour Excel), car chaque format a sa propre façon de les gérer.
# ---------------------------------------------------------------------------

#' Les statistiques d'un modèle de texte, ex. "{p} % ({n})" -> c("p", "n")
#' @noRd
stats_du_modele <- function(modele) {
  m <- regmatches(modele, gregexpr("\\{[^}]+\\}", modele))[[1]]
  gsub("[{}]", "", m)
}

#' Nombre de décimales pour chaque statistique d'un modèle
#' @noRd
digits_du_modele <- function(modele, dec_pct, dec_cont, categoriel = TRUE) {
  s <- stats_du_modele(modele)
  vapply(s, function(x) {
    if (grepl("^(n|N)(_|$)", x) || x %in% c("N_obs", "N_miss", "N_nonmiss")) 0L
    else if (categoriel) as.integer(dec_pct) else as.integer(dec_cont)
  }, integer(1))
}

#' Les notes sous le tableau (lecture, champ, source)
#' @noRd
notes_tableau <- function(lecture = "", champ = "", source = "") {
  n <- character(0)
  if (nzchar(lecture)) n <- c(n, paste0("Lecture : ", lecture))
  if (nzchar(champ)) n <- c(n, paste0("Champ : ", champ))
  if (nzchar(source)) n <- c(n, paste0("Source : ", source))
  n
}

#' Échapper un texte pour l'écrire entre guillemets dans le code
#' @noRd
guill <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')

#' Générer le code d'un tableau gtsummary, par sections
#'
#' @param objet_name nom de la base ou du design
#' @param type "df", "survey" ou "srvyr"
#' @param include variables du tableau
#' @param by variable en colonnes (ou "" / NULL pour un tri à plat)
#' @param labels vecteur nommé : intitulé de chaque variable ("" = garder)
#' @param stat_cat,stat_cont modèles de statistiques ("{p} % ({n})"...)
#' @param continuous2 présenter les variables continues sur plusieurs lignes
#' @param stat_cont2 vecteur de modèles, un par ligne (si continuous2)
#' @param dec_pct,dec_cont décimales des pourcentages et des statistiques continues
#' @param percent "column", "row" ou "cell"
#' @param non_ponderes sur un design : afficher les effectifs non pondérés
#' @param missing "no", "ifany" ou "always" ; missing_text : intitulé des NA
#' @param tri_frequence trier les modalités par fréquence
#' @param options vecteur logique nommé : overall, n, p, simuler_p, ci, gras, italique, entetes
#' @param titre,sous_titre,lecture,champ,source textes
#' @param exports formats : "docx", "xlsx", "png", "html", "pdf"
#' @param fichier nom des fichiers exportés (sans extension) ; dossier : dossier de sortie
#' @param nom nom de l'objet tableau
#' @return une liste nommée de morceaux de code
#' @export
tab_code <- function(objet_name, type = c("df", "survey", "srvyr"), include, by = NULL,
                     labels = NULL, stat_cat = "{p} % ({n})", stat_cont = "{mean} ({sd})",
                     continuous2 = FALSE, stat_cont2 = c("{mean} ({sd})", "{median} [{p25} ; {p75}]"),
                     dec_pct = 1, dec_cont = 1, percent = "column", non_ponderes = TRUE,
                     missing = "ifany", missing_text = "Valeurs manquantes", tri_frequence = FALSE,
                     options = c(overall = FALSE, n = FALSE, p = FALSE, simuler_p = FALSE, ci = FALSE,
                                 gras = TRUE, italique = FALSE, entetes = TRUE),
                     titre = "", sous_titre = "", lecture = "", champ = "", source = "",
                     exports = character(0), fichier = "tableau", dossier = "Sorties", nom = "tab") {
  type <- match.arg(type)
  if (identical(by, "")) by <- NULL
  opt <- function(x) isTRUE(options[[x]])
  design <- type != "df"
  o <- bt(objet_name)
  t_ <- bt(nom)
  s <- list()

  # sur un design, effectifs non pondérés
  np <- function(modele) if (design && non_ponderes) gsub("\\{(n|N)\\}", "{\\1_unweighted}", modele) else modele
  stat_cat <- np(stat_cat)

  libs <- c("library(gtsummary)")
  if (design) libs <- c(libs, "library(survey)")
  s$packages <- paste(c(
    "## Tableau créé avec TabR() (nécessite library(tidyverse))",
    libs,
    'theme_gtsummary_language(language = "fr", decimal.mark = ",", big.mark = " ")'
  ), collapse = "\n")

  # --- arguments de tbl_summary / tbl_svysummary
  a <- c(sprintf("include = %s", vec_txt(bt(include), quotes = FALSE)))
  if (!is.null(by)) a <- c(a, sprintf("by = %s", bt(by)), sprintf('percent = "%s"', percent))
  if (continuous2) {
    stats <- sprintf('statistic = list(\n      all_categorical() ~ %s,\n      all_continuous2() ~ %s\n    )', guill(stat_cat), vec_txt(stat_cont2))
    dig_cont <- unlist(lapply(stat_cont2, digits_du_modele, dec_pct, dec_cont, categoriel = FALSE))
    a <- c(a, "type = all_continuous() ~ \"continuous2\"", stats,
           sprintf("digits = list(\n      all_categorical() ~ %s,\n      all_continuous2() ~ %s\n    )",
                   vec_txt(digits_du_modele(stat_cat, dec_pct, dec_cont), quotes = FALSE), vec_txt(dig_cont, quotes = FALSE)))
  } else {
    a <- c(a,
           sprintf("statistic = list(\n      all_categorical() ~ %s,\n      all_continuous() ~ %s\n    )", guill(stat_cat), guill(stat_cont)),
           sprintf("digits = list(\n      all_categorical() ~ %s,\n      all_continuous() ~ %s\n    )",
                   vec_txt(digits_du_modele(stat_cat, dec_pct, dec_cont), quotes = FALSE),
                   vec_txt(digits_du_modele(stat_cont, dec_pct, dec_cont, categoriel = FALSE), quotes = FALSE)))
  }
  if (!is.null(labels)) {
    lab <- labels[nzchar(trimws(labels)) & names(labels) %in% include]
    if (length(lab) > 0) {
      a <- c(a, sprintf("label = list(\n%s\n    )",
                        paste(sprintf("      %s ~ %s", bt(names(lab)), vapply(lab, guill, character(1))), collapse = ",\n")))
    }
  }
  a <- c(a, sprintf('missing = "%s"', missing))
  if (missing != "no" && nzchar(missing_text)) a <- c(a, sprintf("missing_text = %s", guill(missing_text)))
  if (tri_frequence) a <- c(a, 'sort = all_categorical() ~ "frequency"')

  fn <- if (design) "tbl_svysummary" else "tbl_summary"
  chaine <- sprintf("%s <- %s |>\n  %s(\n    %s\n  )", t_, o, fn, paste(a, collapse = ",\n    "))

  # --- ajouts
  ajouts <- character(0)
  if (!is.null(by) && opt("overall")) ajouts <- c(ajouts, 'add_overall(col_label = "**Ensemble**")')
  if (opt("n")) ajouts <- c(ajouts, "add_n()")
  if (!is.null(by) && opt("p")) {
    if (!design && opt("simuler_p")) {
      ajouts <- c(ajouts, 'add_p(\n    test = all_categorical() ~ "chisq.test",\n    test.args = all_tests("chisq.test") ~ list(simulate.p.value = TRUE)\n  )')
    } else {
      ajouts <- c(ajouts, "add_p()")
    }
  }
  if (opt("ci")) ajouts <- c(ajouts, "add_ci()")
  if (opt("entetes")) {
    n_txt <- if (design && non_ponderes) "n_unweighted" else "n"
    N_txt <- if (design && non_ponderes) "N_unweighted" else "N"
    ajouts <- c(ajouts, if (!is.null(by)) {
      sprintf('modify_header(all_stat_cols() ~ "**{level}** ({%s} obs.)")', n_txt)
    } else {
      sprintf('modify_header(all_stat_cols() ~ "**Ensemble** ({%s} obs.)")', N_txt)
    })
  }
  if (opt("gras")) ajouts <- c(ajouts, "bold_labels()")
  if (opt("italique")) ajouts <- c(ajouts, "italicize_levels()")
  if (length(ajouts) > 0) chaine <- paste0(chaine, " |>\n  ", paste(ajouts, collapse = " |>\n  "))
  s$tableau <- paste0("## Le tableau\n", chaine, "\n", t_)

  # --- rendu avec titres et notes (gt) : c'est aussi ce que montre l'aperçu
  notes <- notes_tableau(lecture, champ, source)
  rendu <- sprintf("%s_gt <- %s |>\n  as_gt()", nom, t_)
  if (nzchar(titre) || nzchar(sous_titre)) {
    rendu <- paste0(rendu, sprintf(" |>\n  gt::tab_header(title = %s%s)", guill(titre),
                                   if (nzchar(sous_titre)) sprintf(", subtitle = %s", guill(sous_titre)) else ""))
  }
  for (n in notes) rendu <- paste0(rendu, sprintf(" |>\n  gt::tab_source_note(%s)", guill(n)))
  s$rendu <- paste0("## Le tableau avec son titre et ses notes\n", rendu, "\n", nom, "_gt")

  # --- exports
  ex <- character(0)
  chemin <- function(ext) guill(file.path(dossier, paste0(fichier, ".", ext)))
  if ("docx" %in% exports) {
    w <- sprintf("%s |>\n  as_flex_table()", t_)
    if (nzchar(sous_titre)) w <- paste0(w, sprintf(" |>\n  flextable::add_header_lines(values = %s)", guill(sous_titre)))
    if (nzchar(titre)) w <- paste0(w, sprintf(" |>\n  flextable::set_caption(caption = %s)", guill(titre)))
    if (length(notes) > 0) w <- paste0(w, sprintf(" |>\n  flextable::add_footer_lines(values = %s)", vec_txt(notes)))
    w <- paste0(w, sprintf(" |>\n  flextable::save_as_docx(path = %s)", chemin("docx")))
    ex <- c(ex, paste0("## Export Word (nécessite le package flextable)\n", w))
  }
  if ("xlsx" %in% exports) {
    x <- sprintf("%s |>\n  as_hux_table()", t_)
    if (nzchar(titre)) x <- paste0(x, sprintf(" |>\n  huxtable::set_caption(%s)", guill(paste(c(titre, if (nzchar(sous_titre)) sous_titre), collapse = " - "))))
    for (n in notes) x <- paste0(x, sprintf(" |>\n  huxtable::add_footnote(%s)", guill(n)))
    x <- paste0(x, sprintf(" |>\n  huxtable::quick_xlsx(file = %s, open = FALSE)", chemin("xlsx")))
    ex <- c(ex, paste0("## Export Excel (nécessite les packages huxtable et openxlsx)\n", x))
  }
  if ("html" %in% exports) {
    ex <- c(ex, paste0("## Export html (page web, à ouvrir dans un navigateur)\n", sprintf("gt::gtsave(%s_gt, filename = %s)", nom, chemin("html"))))
  }
  if ("png" %in% exports) {
    ex <- c(ex, paste0("## Export image png (nécessite le package webshot2 et le navigateur Chrome ou Edge)\n",
                       sprintf("gt::gtsave(%s_gt, filename = %s, expand = 10)", nom, chemin("png"))))
  }
  if ("pdf" %in% exports) {
    ex <- c(ex, paste0("## Export pdf (nécessite le package webshot2 et le navigateur Chrome ou Edge)\n",
                       sprintf("gt::gtsave(%s_gt, filename = %s)", nom, chemin("pdf"))))
  }
  if (length(ex) > 0) {
    s$exports <- paste(c(sprintf('dir.create(%s, showWarnings = FALSE) # crée le dossier s\'il n\'existe pas', guill(dossier)), ex), collapse = "\n\n")
  }
  s
}

#' @noRd
tab_code_texte <- function(sections) paste(unlist(sections), collapse = "\n\n")
