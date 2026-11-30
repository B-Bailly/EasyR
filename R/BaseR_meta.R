# ---------------------------------------------------------------------------
# BaseR_meta.R : décrire une variable et suggérer un format
#
# Ces fonctions ne dépendent pas de shiny : on peut les tester dans la console.
#   BaseR_meta(d$b2)
#   BaseR_meta(d$age)
# ---------------------------------------------------------------------------

#' Intitulé (étiquette de variable) d'une variable, ou "" s'il n'y en a pas
#' @noRd
var_label_or_empty <- function(x) {
  lab <- attr(x, "label", exact = TRUE)
  if (is.null(lab)) "" else as.character(lab)[1]
}

#' Décrire une variable et suggérer un format
#'
#' Calcule quelques indicateurs simples (format actuel, valeurs manquantes,
#' nombre de valeurs différentes) et propose un format, avec une explication.
#' La suggestion n'est qu'une suggestion : c'est le dictionnaire des codes
#' qui fait foi.
#'
#' @param x un vecteur (une colonne d'une base de données)
#' @param seuil_codes nombre maximal de valeurs entières différentes en dessous
#'   duquel une variable numérique est soupçonnée d'être une variable
#'   catégorielle codée en chiffres
#' @return une liste
#' @export
BaseR_meta <- function(x, seuil_codes = 12) {
  n <- length(x)
  n_na <- sum(is.na(x))
  vals <- x[!is.na(x)]
  n_dist <- length(unique(vals))
  val_labels <- attr(x, "labels", exact = TRUE)
  est_labelled <- !is.null(val_labels)

  suggestion <- "garder"
  raison <- "Le format actuel semble adapté."

  if (est_labelled) {
    suggestion <- "factor"
    raison <- "La variable porte des étiquettes de valeurs (labelled) : c'est une variable catégorielle codée. to_factor() utilisera les étiquettes comme modalités."
  } else if (is.numeric(x)) {
    entiers <- n_dist > 0 && all(vals == round(vals))
    if (entiers && n_dist <= seuil_codes) {
      suggestion <- "factor"
      raison <- sprintf(
        "Seulement %d valeurs entières différentes : ce sont probablement des codes de modalités (1 = ..., 2 = ...). Vérifiez dans le dictionnaire des codes avant de convertir.",
        n_dist
      )
    } else {
      raison <- "Variable numérique avec de nombreuses valeurs : sans doute une variable continue."
    }
  } else if (is.character(x)) {
    en_nombres <- suppressWarnings(as.numeric(vals))
    if (n_dist > 0 && !anyNA(en_nombres)) {
      if (n_dist > 15) {
        suggestion <- "numeric"
        raison <- "Des nombres stockés comme du texte, avec beaucoup de valeurs différentes : sans doute une variable continue mal importée."
      } else {
        suggestion <- "factor"
        raison <- "Des codes numériques stockés comme du texte : sans doute une variable catégorielle."
      }
    } else if (n_dist <= 30) {
      suggestion <- "factor"
      raison <- "Du texte avec peu de valeurs différentes : variable catégorielle."
    } else {
      raison <- "Du texte avec beaucoup de valeurs différentes : réponse libre ou identifiant ? À garder en character."
    }
  } else if (is.factor(x)) {
    en_nombres <- suppressWarnings(as.numeric(levels(x)))
    if (!anyNA(en_nombres) && nlevels(x) > 15) {
      suggestion <- "numeric"
      raison <- "Un facteur dont les niveaux sont des nombres : sans doute une variable continue. Attention, as.numeric() seul renverrait les numéros des niveaux : il faut passer par as.character()."
    } else {
      raison <- "Variable déjà au format factor."
    }
  }

  list(
    classe = class(x)[1],
    n = n,
    n_na = n_na,
    pct_na = if (n > 0) round(100 * n_na / n, 1) else NA,
    n_dist = n_dist,
    label = var_label_or_empty(x),
    labelled = est_labelled,
    suggestion = suggestion,
    raison = raison
  )
}

#' Résumé d'une variable pour l'aperçu (tri à plat ou indicateurs)
#' @noRd
BaseR_apercu <- function(x, max_modalites = 15) {
  if (!is.null(attr(x, "labels", exact = TRUE)) && requireNamespace("labelled", quietly = TRUE)) {
    x <- labelled::to_factor(x)
  }
  continue <- is.numeric(x) && length(unique(x[!is.na(x)])) > 12
  if (continue) {
    q <- stats::quantile(x, c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
    data.frame(
      Indicateur = c("Minimum", "1er quartile", "Médiane", "Moyenne", "3e quartile", "Maximum", "NA"),
      Valeur = c(q[1], q[2], q[3], mean(x, na.rm = TRUE), q[4], q[5], sum(is.na(x))),
      check.names = FALSE
    )
  } else {
    tab <- sort(table(x, useNA = "ifany"), decreasing = TRUE)
    tab <- utils::head(tab, max_modalites)
    data.frame(
      Modalité = ifelse(is.na(names(tab)), "NA", names(tab)),
      n = as.integer(tab),
      `%` = round(100 * as.integer(tab) / length(x), 1),
      check.names = FALSE
    )
  }
}
