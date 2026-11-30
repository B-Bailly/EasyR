# ---------------------------------------------------------------------------
# GeomR_code.R : écrire le code d'une analyse factorielle
#
# Méthodes : ACM (FactoMineR::MCA), ACM spécifique (GDAtools::speMCA),
# AFC (FactoMineR::CA) et ACP (FactoMineR::PCA, avec ou sans centrage-réduction).
# Les poids viennent d'une variable de pondération (base de données) ou du
# design lui-même (weights(design)).
# ---------------------------------------------------------------------------

#' Générer le code d'une analyse factorielle, par sections
#'
#' @param objet_name nom de la base ou du design
#' @param type "df", "survey" ou "srvyr"
#' @param methode "acm", "acmspe", "afc" ou "acp"
#' @param actives variables actives (ACM, ACM spécifique, ACP)
#' @param sups variables qualitatives supplémentaires
#' @param ligne,colonne variables en ligne et en colonne (AFC)
#' @param poids variable de pondération (base de données seulement), ou NULL
#' @param excl modalités à exclure de l'ACM spécifique, sous la forme "variable.modalité"
#' @param centrer_reduire ACP : centrer et réduire les variables (TRUE) ou seulement les centrer (FALSE)
#' @param labelled_present y a-t-il des variables étiquetées (labelled) ?
#' @param nom nom de l'objet résultat
#' @return une liste nommée de morceaux de code
#' @export
geom_code <- function(objet_name, type = c("df", "survey", "srvyr"),
                        methode = c("acm", "acmspe", "afc", "acp"),
                        actives = NULL, sups = NULL, ligne = NULL, colonne = NULL,
                        poids = NULL, excl = NULL, centrer_reduire = TRUE,
                        labelled_present = FALSE, nom = "res") {
  type <- match.arg(type)
  methode <- match.arg(methode)
  if (identical(poids, "")) poids <- NULL
  o <- bt(objet_name)
  r <- bt(nom)
  s <- list()

  libs <- c("library(FactoMineR)", "library(factoextra)", "library(explor)")
  if (methode %in% c("acm", "acmspe")) libs <- c(libs, "library(GDAtools)")
  s$packages <- paste(c("## Analyse factorielle créée avec GeomR() (nécessite library(tidyverse))", libs), collapse = "\n")

  # --- source des données et des poids
  pondere <- type != "df" || !is.null(poids)
  col_poids <- if (type != "df") ".poids" else if (!is.null(poids)) bt(poids) else NULL
  depart <- if (type == "df") o else sprintf("%s$variables |>\n  mutate(.poids = weights(%s))", o, o)

  if (methode == "afc") {
    vars <- c(bt(ligne), bt(colonne), col_poids)
    prep <- c(
      "## Préparation des données",
      sprintf("dafc <- %s |>\n  select(%s)%s",
              depart, paste(vars, collapse = ", "),
              if (labelled_present) " |>\n  labelled::unlabelled() # les variables étiquetées deviennent des facteurs" else "")
    )
    tab <- if (pondere) {
      sprintf("tab <- xtabs(%s ~ %s + %s, data = dafc) # effectifs pondérés", col_poids, bt(ligne), bt(colonne))
    } else {
      sprintf("tab <- table(dafc$%s, dafc$%s)", bt(ligne), bt(colonne))
    }
    s$preparation <- paste(c(prep, "", "## Le tableau de contingence", tab, "tab"), collapse = "\n")
    s$calcul <- paste0("## Calcul de l'AFC\n", sprintf("%s <- CA(as.data.frame.matrix(tab), graph = FALSE)", r))
    s$interpretation <- paste(c(
      "## Valeurs propres : part de l'information (inertie) portée par chaque axe",
      sprintf("fviz_eig(%s)", r),
      sprintf("summary(%s)", r)
    ), collapse = "\n")
    s$graphiques <- paste(c(
      "## Le plan factoriel : lignes et colonnes proches sont associées",
      sprintf("fviz_ca_biplot(%s, repel = TRUE)", r),
      "",
      "## Exploration interactive : à lancer dans la console",
      sprintf("# explor(%s)", r)
    ), collapse = "\n")
    return(s)
  }

  # --- ACM, ACM spécifique, ACP : préparation d'une base à part
  d_nom <- if (methode == "acp") "dacp" else "dacm"
  if (methode == "acp") {
    vars <- c(bt(actives), bt(sups), col_poids)
  } else {
    vars <- c(bt(sups), bt(actives), col_poids) # comme dans le cours : variables supplémentaires d'abord
  }
  prep <- c(
    if (methode == "acp") "## Préparation : variables actives (quantitatives) d'abord, puis variables supplémentaires" else "## Préparation : variables supplémentaires d'abord, puis variables actives",
    sprintf("%s <- %s |>\n  select(\n%s\n  ) |>\n  drop_na() # les NA compliquent beaucoup le calcul et la lecture",
            d_nom, depart, lignes_de_noms(vars, par_ligne = 5))
  )
  if (labelled_present && methode != "acp") {
    prep <- c(prep, sprintf("%s <- labelled::unlabelled(%s) # les variables étiquetées deviennent des facteurs", d_nom, d_nom))
  }
  if (pondere) {
    prep <- c(prep,
              sprintf("poids <- %s$%s # les poids, sur exactement les mêmes lignes", d_nom, col_poids),
              sprintf("%s <- %s |> select(-%s)", d_nom, d_nom, col_poids))
  }
  if (methode == "acp") {
    if (length(sups) > 0) {
      prep <- c(prep, sprintf("%s <- %s |>\n  mutate(across(%s, as.numeric), across(%s, %s))",
                              d_nom, d_nom, vec_txt(bt(actives), quotes = FALSE), vec_txt(bt(sups), quotes = FALSE),
                              if (labelled_present) "labelled::to_factor" else "as.factor"))
    } else {
      prep <- c(prep, sprintf("%s <- %s |> mutate(across(everything(), as.numeric))", d_nom, d_nom))
    }
  } else {
    prep <- c(prep, sprintf("%s <- %s |> mutate(across(everything(), as.factor))", d_nom, d_nom))
  }
  s$preparation <- paste(prep, collapse = "\n")

  rw <- if (pondere) ", row.w = poids" else ""
  n_act <- length(actives)
  n_sup <- length(sups)

  if (methode == "acm") {
    qs <- if (n_sup > 0) sprintf(", quali.sup = 1:%d", n_sup) else ""
    s$calcul <- paste0("## Calcul de l'ACM\n", sprintf("%s <- MCA(%s%s%s, graph = FALSE)", r, d_nom, qs, rw))
    s$interpretation <- paste(c(
      "## Valeurs propres : combien d'axes retenir ?",
      sprintf("fviz_eig(%s)", r),
      sprintf("modif.rate(%s)$modif # taux modifiés de Benzécri, plus réalistes en ACM", r),
      "",
      "## Contributions des modalités aux axes 1 et 2 (on interprète celles au-dessus de la ligne pointillée)",
      sprintf("fviz_contrib(%s, choice = \"var\", axes = 1)", r),
      sprintf("fviz_contrib(%s, choice = \"var\", axes = 2)", r)
    ), collapse = "\n")
    s$graphiques <- paste(c(
      "## Le plan factoriel des modalités (actives et supplémentaires)",
      sprintf("fviz_mca_var(%s, repel = TRUE)", r),
      "",
      "## Le nuage des individus",
      sprintf("ggcloud_indiv(%s, col = \"lightgrey\")", r),
      "",
      "## Exploration interactive : à lancer dans la console",
      sprintf("# explor(%s)", r)
    ), collapse = "\n")
  }

  if (methode == "acmspe") {
    calc <- c(
      "## Les variables actives seules (speMCA ne gère pas les variables supplémentaires dans le calcul)",
      sprintf("actives <- %s |> select(%s)", d_nom, paste(bt(actives), collapse = ", ")),
      "",
      "## Les modalités exclues du calcul (« modalités passives ») : NSP, refus, modalités rares...",
      "getindexcat(actives) # la liste des modalités, sous la forme variable.modalité",
      if (length(excl) > 0) sprintf("excl <- which(getindexcat(actives) %%in%% %s)", vec_txt(excl)) else "excl <- NULL # aucune modalité exclue : c'est alors une ACM classique",
      "",
      "## Calcul de l'ACM spécifique",
      sprintf("%s <- speMCA(actives, excl = excl%s)", r, rw)
    )
    s$calcul <- paste(calc, collapse = "\n")
    s$interpretation <- paste(c(
      "## Valeurs propres et taux modifiés",
      sprintf("%s$eig", r),
      sprintf("modif.rate(%s)$modif", r),
      "",
      "## Contributions des modalités aux axes 1 et 2",
      sprintf("dimcontrib(%s, dim = c(1, 2))", r)
    ), collapse = "\n")
    g <- c(
      "## Le plan factoriel des modalités actives",
      sprintf("p <- ggcloud_variables(%s, shapes = FALSE)", r),
      "p"
    )
    if (n_sup > 0) {
      g <- c(g, "", "## Projection des variables supplémentaires",
             vapply(sups, function(v) sprintf("ggadd_supvar(p, %s, %s$%s)", r, d_nom, bt(v)), character(1)))
    }
    g <- c(g, "", "## Exploration interactive : à lancer dans la console", sprintf("# explor(%s)", r))
    s$graphiques <- paste(g, collapse = "\n")
  }

  if (methode == "acp") {
    qs <- if (n_sup > 0) sprintf(", quali.sup = %d:%d", n_act + 1, n_act + n_sup) else ""
    s$calcul <- paste0(
      "## Calcul de l'ACP\n",
      if (centrer_reduire) "## scale.unit = TRUE : les variables sont centrées et réduites (normalisées), elles pèsent toutes autant\n"
      else "## scale.unit = FALSE : les variables sont seulement centrées ; celles qui ont la plus grande variance pèsent plus\n",
      sprintf("%s <- PCA(%s, scale.unit = %s%s%s, graph = FALSE)", r, d_nom, centrer_reduire, qs, rw)
    )
    s$interpretation <- paste(c(
      "## Valeurs propres : combien d'axes retenir ?",
      sprintf("fviz_eig(%s)", r),
      "",
      "## Contributions des variables aux axes 1 et 2",
      sprintf("fviz_contrib(%s, choice = \"var\", axes = 1)", r),
      sprintf("fviz_contrib(%s, choice = \"var\", axes = 2)", r)
    ), collapse = "\n")
    s$graphiques <- paste(c(
      "## Le cercle des corrélations",
      sprintf("fviz_pca_var(%s, repel = TRUE)", r),
      "",
      "## Exploration interactive : à lancer dans la console",
      sprintf("# explor(%s)", r)
    ), collapse = "\n")
  }
  s
}

#' @noRd
geom_code_texte <- function(sections) paste(unlist(sections), collapse = "\n\n")
