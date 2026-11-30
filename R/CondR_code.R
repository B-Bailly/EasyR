# ---------------------------------------------------------------------------
# CondR_code.R : écrire le code des recodages avancés
#
# Trois familles :
#   - conditions : règles « SI ... ALORS ... » (case_when), croisement de variables (paste) ;
#   - calculs : formule libre, calcul conditionnel (case_when avec une valeur par défaut) ;
#   - grappes de variables : compter, proportion, somme, moyenne, « au moins un / aucun / tous »,
#     recodage en série (across).
#
# Chaque opération est décrite par une liste avec :
#   nom   : le nom de la nouvelle variable (NULL pour un recodage en série) ;
#   expr  : le code R qui la calcule (à l'intérieur de mutate()) ;
#   titre : une description en français, reprise en commentaire dans le code.
#
# Exemple, à tester dans la console :
#   c1 <- cond_txt("sexe", "==", "2", numerique = TRUE)
#   c2 <- cond_txt("age", ">=", "50", numerique = TRUE)
#   r1 <- regle_txt(list(c1, c2), "et", "Femmes de 50 ans et plus")
#   cat(condr_code("d", "df", list(op_regles("groupe", list(r1), defaut = "Autres"))))
# ---------------------------------------------------------------------------

OPERATEURS <- c(
  "est égal à" = "==",
  "est différent de" = "!=",
  "fait partie de" = "%in%",
  "ne fait pas partie de" = "!%in%",
  "est inférieur à" = "<",
  "est inférieur ou égal à" = "<=",
  "est supérieur à" = ">",
  "est supérieur ou égal à" = ">=",
  "est manquant (NA)" = "is.na",
  "n'est pas manquant" = "!is.na"
)

#' Écrire des valeurs dans le code : entre guillemets pour du texte, sans pour des nombres
#' @noRd
valeurs_txt <- function(vals, numerique) {
  if (numerique) {
    v <- suppressWarnings(as.numeric(vals))
    vals <- ifelse(is.na(v), paste0('"', vals, '"'), format(v, scientific = FALSE, trim = TRUE))
  } else {
    vals <- paste0('"', gsub('"', '\\\\"', vals), '"')
  }
  vals
}

#' Une condition, en code R (ou NULL si elle est incomplète)
#'
#' @param var nom de la variable
#' @param op opérateur (voir OPERATEURS)
#' @param vals valeur(s)
#' @param numerique la variable est-elle numérique (y compris codée avec labelled) ?
#' @export
cond_txt <- function(var, op, vals = NULL, numerique = FALSE) {
  if (is.null(var) || !nzchar(var) || is.null(op) || !nzchar(op)) return(NULL)
  v <- bt(var)
  if (op == "is.na") return(sprintf("is.na(%s)", v))
  if (op == "!is.na") return(sprintf("!is.na(%s)", v))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) return(NULL)
  w <- valeurs_txt(vals, numerique)
  if (op %in% c("==", "%in%") && length(w) > 1) return(sprintf("%s %%in%% %s", v, vec_txt(w, quotes = FALSE)))
  if (op == "%in%") return(sprintf("%s == %s", v, w[1]))
  if (op %in% c("!=", "!%in%") && length(w) > 1) return(sprintf("!(%s %%in%% %s)", v, vec_txt(w, quotes = FALSE)))
  if (op == "!%in%") return(sprintf("%s != %s", v, w[1]))
  sprintf("%s %s %s", v, op, w[1])
}

#' Assembler plusieurs conditions avec ET ou OU, entre parenthèses
#' @noRd
assembler_conditions <- function(conds, lien = c("et", "ou")) {
  lien <- match.arg(lien)
  conds <- Filter(Negate(is.null), conds)
  if (length(conds) == 0) return(NULL)
  if (length(conds) == 1) return(conds[[1]])
  paste0("(", paste(unlist(conds), collapse = if (lien == "et") " & " else " | "), ")")
}

#' Une règle « condition ~ résultat »
#' @noRd
regle_txt <- function(conds, lien, resultat) {
  cond <- assembler_conditions(conds, lien)
  if (is.null(cond) || !nzchar(resultat)) return(NULL)
  list(condition = cond, resultat = resultat)
}

# ---------------------------------------------------------------- opérations

#' Opération : règles successives (case_when)
#' @noRd
op_regles <- function(nom, regles, defaut = "", en_facteur = TRUE) {
  if (length(regles) == 0) return(NULL)
  lignes <- vapply(regles, function(r) sprintf('    %s ~ "%s"', r$condition, r$resultat), character(1))
  if (nzchar(defaut)) lignes <- c(lignes, sprintf('    .default = "%s"', defaut))
  expr <- paste0("case_when(\n", paste(lignes, collapse = ",\n"), "\n  )")
  if (en_facteur) {
    niveaux <- unique(c(vapply(regles, `[[`, "", "resultat"), if (nzchar(defaut)) defaut))
    expr <- sprintf("factor(\n  %s,\n  levels = %s # modalités dans l'ordre des règles\n)", expr, vec_txt(niveaux))
  }
  list(nom = nom, expr = expr, titre = sprintf("%s : recodage conditionnel (%d règle%s)", nom, length(regles), if (length(regles) > 1) "s" else ""))
}

#' Opération : croiser des variables en collant leurs modalités
#' @noRd
op_croisement <- function(nom, vars, labelled_vars = character(0), sep = " - ") {
  if (length(vars) < 2) return(NULL)
  morceaux <- vapply(vars, function(v) if (v %in% labelled_vars) sprintf("labelled::to_factor(%s)", bt(v)) else bt(v), character(1))
  expr <- sprintf('as.factor(paste(%s, sep = "%s"))', paste(morceaux, collapse = ", "), sep)
  list(nom = nom, expr = expr, titre = sprintf("%s : croisement de %s", nom, paste(vars, collapse = " et ")))
}

#' Opération : formule libre
#' @noRd
op_formule <- function(nom, formule) {
  if (!nzchar(trimws(formule))) return(NULL)
  list(nom = nom, expr = trimws(formule), titre = sprintf("%s : calcul", nom))
}

#' Opération : calcul conditionnel (comme n_livres dans le cours)
#' @noRd
op_calcul_conditionnel <- function(nom, condition, si_vrai, si_faux) {
  if (is.null(condition) || !nzchar(trimws(si_vrai))) return(NULL)
  lignes <- sprintf("    %s ~ %s", condition, trimws(si_vrai))
  if (nzchar(trimws(si_faux))) lignes <- c(lignes, sprintf("    .default = %s", trimws(si_faux)))
  list(nom = nom, expr = paste0("case_when(\n", paste(lignes, collapse = ",\n"), "\n  )"),
       titre = sprintf("%s : calcul conditionnel", nom))
}

#' Opération sur une grappe de variables
#'
#' @param operation "compter", "proportion", "somme", "moyenne", "au_moins_un", "aucun", "tous"
#' @param valeur la valeur comptée (par exemple 1 pour « oui »)
#' @param na_si_tout_na si TRUE, une personne sans aucune réponse (non concernée) obtient NA, et non 0
#' @param pourcentage pour la proportion : multiplier par 100
#' @noRd
op_grappe <- function(nom, vars, operation, valeur = "1", numerique = TRUE,
                      na_si_tout_na = FALSE, pourcentage = FALSE) {
  if (length(vars) < 2) return(NULL)
  liste <- lignes_de_noms(bt(vars), par_ligne = 6, indent = "      ")
  sel <- sprintf("pick(\n%s\n    )", liste)
  val <- valeurs_txt(valeur, numerique)
  expr <- switch(operation,
    compter = sprintf("rowSums(%s == %s, na.rm = TRUE)", sel, val),
    proportion = sprintf("%srowMeans(%s == %s, na.rm = TRUE)", if (pourcentage) "100 * " else "", sel, val),
    somme = sprintf("rowSums(%s, na.rm = TRUE)", sel),
    moyenne = sprintf("rowMeans(%s, na.rm = TRUE)", sel),
    au_moins_un = sprintf('if_else(if_any(c(\n%s\n    ), ~ .x == %s), "Oui", "Non", missing = "Non")', liste, val),
    aucun = sprintf('if_else(if_any(c(\n%s\n    ), ~ .x == %s), "Non", "Oui", missing = "Oui")', liste, val),
    tous = sprintf('if_else(if_all(c(\n%s\n    ), ~ .x == %s), "Oui", "Non", missing = "Non")', liste, val)
  )
  if (na_si_tout_na && operation %in% c("compter", "proportion", "somme", "moyenne", "au_moins_un", "aucun", "tous")) {
    na_val <- if (operation %in% c("au_moins_un", "aucun", "tous")) "NA_character_" else "NA_real_"
    expr <- sprintf("if_else(\n    if_all(c(\n%s\n    ), is.na),\n    %s, # aucune réponse : personne non concernée\n    %s\n  )",
                    liste, na_val, expr)
  }
  libelles <- c(compter = "nombre de réponses", proportion = "proportion de réponses", somme = "somme",
                moyenne = "moyenne", au_moins_un = "au moins une réponse", aucun = "aucune réponse", tous = "toutes les réponses")
  list(nom = nom, expr = expr,
       titre = sprintf("%s : %s %s parmi %d variables", nom, libelles[[operation]],
                       if (operation %in% c("somme", "moyenne")) "" else paste0("égale(s) à ", valeur), length(vars)))
}

#' Opération : le même recodage pour toute une grappe de variables (across)
#'
#' @param correspondances vecteur nommé : ancienne valeur -> nouvel intitulé ("" : NA)
#' @param na_level les NA deviennent cette modalité ("" : on garde les NA)
#' @param suffixe suffixe des nouvelles variables ("" : on remplace les variables)
#' @noRd
op_serie <- function(vars, correspondances, na_level = "", suffixe = "_rec") {
  if (length(vars) < 1 || length(correspondances) == 0) return(NULL)
  lignes <- character(0)
  for (ancien in names(correspondances)) {
    nouveau <- correspondances[[ancien]]
    if (identical(nouveau, ancien)) next
    lignes <- c(lignes, if (nzchar(nouveau)) sprintf('"%s" = "%s"', nouveau, ancien) else sprintf('NULL = "%s"', ancien))
  }
  f <- if (length(lignes) > 0) {
    sprintf("fct_recode(as.character(.x), %s)", paste(lignes, collapse = ", "))
  } else {
    "as.factor(.x)"
  }
  if (nzchar(na_level)) f <- sprintf('fct_na_value_to_level(%s, "%s")', f, na_level)
  expr <- sprintf("across(\n    c(\n%s\n    ),\n    ~ %s%s\n  )",
                  lignes_de_noms(bt(vars), par_ligne = 6, indent = "      "), f,
                  if (nzchar(suffixe)) sprintf(',\n    .names = "{.col}%s"', suffixe) else "")
  list(nom = NULL, expr = expr,
       titre = sprintf("recodage en série de %d variables%s", length(vars),
                       if (nzchar(suffixe)) sprintf(" (nouvelles variables suffixées par %s)", suffixe) else " (les variables sont remplacées)"))
}

# ---------------------------------------------------------------- assemblage

#' Le code « nom = expression » ou « across(...) » d'une opération
#' @noRd
affectation <- function(op, indent = "    ") {
  corps <- gsub("\n", paste0("\n", indent), op$expr, fixed = TRUE)
  if (is.null(op$nom)) paste0(indent, corps) else paste0(indent, bt(op$nom), " = ", corps)
}

#' Assembler le code de toutes les opérations
#'
#' @param objet_name nom de la base ou du design
#' @param type "df", "survey" ou "srvyr"
#' @param ops liste d'opérations
#' @export
condr_code <- function(objet_name, type = c("df", "survey", "srvyr"), ops) {
  type <- match.arg(type)
  ops <- Filter(Negate(is.null), ops)
  if (length(ops) == 0) return("# Aucune opération ajoutée pour l'instant.")
  o <- bt(objet_name)
  entete <- c("## Recodages avancés créés avec CondR() (nécessite library(tidyverse))")
  if (type == "survey") {
    entete <- c(entete,
                "## Le design survey est converti en design srvyr (as_survey) pour pouvoir utiliser mutate() ;",
                "## il reste utilisable avec toutes les fonctions de survey (svytable, svyglm, tbl_svysummary...).",
                sprintf("%s <- srvyr::as_survey(%s)", o, o))
  }
  blocs <- vapply(ops, function(op) {
    paste0("## ", op$titre, "\n", sprintf("%s <- %s |>\n  mutate(\n%s\n  )", o, o, affectation(op)))
  }, character(1))
  paste(c(paste(entete, collapse = "\n"), blocs), collapse = "\n\n")
}

#' Appliquer des opérations à une base, pour l'aperçu
#'
#' On exécute le code généré lui-même avec dplyr::mutate() : l'aperçu montre
#' exactement ce que donnera le code.
#' @noRd
condr_appliquer <- function(d, ops) {
  ops <- Filter(Negate(is.null), ops)
  if (length(ops) == 0) return(d)
  env <- new.env(parent = asNamespace("dplyr"))
  if (requireNamespace("forcats", quietly = TRUE)) {
    for (f in c("fct_recode", "fct_na_value_to_level", "fct_relevel", "fct_collapse")) assign(f, getExportedValue("forcats", f), envir = env)
  }
  env$.d <- d
  for (op in ops) {
    txt <- sprintf(".d <- dplyr::mutate(.d,\n%s\n)", affectation(op))
    eval(parse(text = txt), envir = env)
  }
  env$.d
}
