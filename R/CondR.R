# ---------------------------------------------------------------------------
# CondR.R : recodages avancés en clic-bouton
#   - conditions (case_when, croisements) ;
#   - calculs (formule libre, calcul conditionnel) ;
#   - grappes de variables (compter, proportion, au moins un..., recodage en série).
# Les opérations s'ajoutent les unes aux autres : une variable créée par une
# opération peut être utilisée dans les suivantes.
# ---------------------------------------------------------------------------

TEXTE_REGLES <- paste(
  "Chaque règle associe une condition (jusqu'à 3 critères, reliés par ET ou par OU) à une modalité.",
  "Les règles sont testées dans l'ordre : chaque individu reçoit la modalité de la PREMIÈRE règle qu'il remplit. Écrivez donc les règles de la plus spécifique à la plus générale (par exemple « femmes de 50 ans et plus » avant « femmes »).",
  "Les individus qui ne remplissent aucune règle reçoivent la valeur par défaut (ou NA si elle est vide).",
  sep = "\n\n"
)

TEXTE_FORMULE <- paste(
  "Écrivez un calcul avec les noms des variables : + - * / ^ (puissance), round(x, 1), log(x), sqrt(x), abs(x).",
  "Exemples : age - a20_musique (ancienneté de la pratique) ; 2018 - age (année de naissance) ; f13_c_1 + f15_c_1.",
  "Utilisez la liste « Insérer une variable » pour éviter les fautes de frappe.",
  sep = "\n\n"
)

TEXTE_GRAPPES <- paste(
  "Une grappe est un ensemble de variables qui codent une même question à choix multiples (par exemple les genres de musique e1001 à e1013, codés 1 = oui, 0 = non).",
  "Compter : nombre de variables égales à la valeur choisie (le nombre de genres écoutés).",
  "Proportion : la même chose, divisée par le nombre de réponses non manquantes.",
  "Somme / moyenne : des valeurs elles-mêmes (pour des variables quantitatives ou des scores).",
  "Au moins un / aucun / tous : une variable Oui/Non.",
  "Recodage en série : le même recodage appliqué à toutes les variables de la grappe (par exemple 0/1 en Non/Oui).",
  sep = "\n\n"
)

TEXTE_NA_GRAPPE <- paste(
  "Avec na.rm = TRUE, une personne qui n'a répondu à aucune des questions (parce qu'on ne les lui a pas posées) obtient 0 : on la compte comme n'ayant aucun genre, ce qui peut être faux.",
  "En cochant cette case, ces personnes obtiennent NA (non concernées).",
  sep = "\n\n"
)

#' Éditeur d'une condition : variable, opérateur, valeur(s)
#' @noRd
ui_condition <- function(prefixe, titre = NULL) {
  shiny::tagList(
    if (!is.null(titre)) shiny::strong(titre),
    shiny::fluidRow(
      shiny::column(4, shiny::selectizeInput(paste0(prefixe, "_var"), NULL, choices = NULL, width = "100%",
                                             options = list(placeholder = "Variable"))),
      shiny::column(3, shiny::selectInput(paste0(prefixe, "_op"), NULL, choices = OPERATEURS, width = "100%")),
      shiny::column(5, shiny::selectizeInput(paste0(prefixe, "_val"), NULL, choices = NULL, multiple = TRUE, width = "100%",
                                             options = list(create = TRUE, placeholder = "Valeur(s) : choisir ou taper",
                                                            plugins = list("remove_button"))))
    )
  )
}

#' Valeurs proposées pour une condition (les codes, avec leur libellé s'il existe)
#' @noRd
valeurs_proposees <- function(x, max = 200) {
  labs <- attr(x, "labels", exact = TRUE)
  vals <- sort(unique(x[!is.na(x)]))
  if (length(vals) > max) return(character(0))
  vals_c <- as.character(vals)
  if (!is.null(labs)) {
    noms <- vapply(vals, function(v) {
      l <- names(labs)[labs == v]
      if (length(l) > 0) sprintf("%s (%s)", l[1], v) else as.character(v)
    }, character(1))
    return(stats::setNames(vals_c, noms))
  }
  vals_c
}

#' Résumé d'une variable pour l'aperçu
#' @noRd
resume_variable <- function(x) {
  if (is.numeric(x) && length(unique(x[!is.na(x)])) > 12) {
    s <- summary(x)
    return(data.frame(Indicateur = names(s), Valeur = round(as.numeric(s), 2)))
  }
  t <- table(x, useNA = "ifany")
  data.frame(Valeur = ifelse(is.na(names(t)), "NA", names(t)), n = as.integer(t),
             `%` = round(100 * as.integer(t) / length(x), 1), check.names = FALSE)
}

#' Recodages avancés en « clic-bouton »
#'
#' Ouvre une interface pour créer de nouvelles variables par :
#' des règles conditionnelles (case_when) et des croisements de variables ;
#' des calculs (formule libre, calcul conditionnel) ; des opérations sur des
#' grappes de variables (compter les réponses à une question à choix
#' multiples, proportion, au moins un / aucun / tous, recodage en série).
#' Fonctionne sur une base de données ou un design pondéré (survey ou srvyr).
#'
#' @param objet une base de données ou un design pondéré
#' @param executer si TRUE, le code est aussi exécuté à la fermeture
#' @return le code généré, de manière invisible
#' @examples
#' \dontrun{
#' CondR(d)
#' }
#' @export
CondR <- function(objet = NULL, executer = TRUE) {
  nom_init <- if (!is.null(objet)) deparse(substitute(objet)) else NULL
  if (is.null(nom_init) && length(objets_dispo()) == 0) {
    stop("Aucune base de données ni design dans l'environnement. Chargez d'abord vos données.")
  }

  bouton_ajout <- function(id) shiny::actionButton(id, "Ajouter au code", icon = shiny::icon("plus"), class = "btn-primary")

  pk <- packages_fonction("CondR", objet)

  ui <- miniUI::miniPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(".petit { color:#666; font-size:0.85em; } pre { white-space: pre-wrap; } .regle { background:#f5f5f5; padding:4px 8px; margin-bottom:4px; font-family: monospace; font-size: 0.85em; }"))),
    miniUI::gadgetTitleBar(
      "CondR : recodages avancés",
      left = miniUI::miniTitleBarCancelButton("cancel", "Annuler"),
      right = miniUI::miniTitleBarButton("done", "Terminé", primary = TRUE)
    ),
    miniUI::miniTabstripPanel(
      onglet_packages(pk),
      # ------------------------------------------------------------ Conditions
      miniUI::miniTabPanel(
        "Conditions", icon = shiny::icon("code-branch"),
        miniUI::miniContentPanel(
          if (is.null(nom_init)) shiny::selectInput("objet_name", "Base de données ou design", choices = objets_dispo()),
          shiny::uiOutput("type_objet"),
          shiny::radioButtons("cond_type", NULL, inline = TRUE,
                              choices = c("Règles « si... alors... » (case_when)" = "regles", "Croiser des variables (paste)" = "croisement")),
          shiny::fluidRow(
            shiny::column(7,
              shiny::textInput("cond_nom", "Nom de la nouvelle variable", value = "groupe"),
              shiny::conditionalPanel(
                "input.cond_type == 'regles'",
                shiny::h5("Nouvelle règle", aide(TEXTE_REGLES)),
                ui_condition("r1", "Critère 1"),
                ui_condition("r2", "Critère 2 (facultatif)"),
                ui_condition("r3", "Critère 3 (facultatif)"),
                shiny::fluidRow(
                  shiny::column(4, shiny::radioButtons("r_lien", "Relier les critères par", choices = c("ET" = "et", "OU" = "ou"), inline = TRUE)),
                  shiny::column(8, shiny::textInput("r_resultat", "Alors la modalité est :", width = "100%"))
                ),
                shiny::actionButton("r_ajouter", "Ajouter cette règle", icon = shiny::icon("plus")),
                shiny::actionButton("r_retirer", "Retirer la dernière règle", icon = shiny::icon("minus")),
                shiny::h5("Règles, dans l'ordre où elles sont testées"),
                shiny::uiOutput("liste_regles"),
                shiny::textInput("r_defaut", shiny::tagList("Pour tous les autres individus", aide("Laissez vide pour qu'ils aient NA.")), value = "Autre"),
                shiny::checkboxInput("r_facteur", "Créer un facteur dont les modalités suivent l'ordre des règles", TRUE)
              ),
              shiny::conditionalPanel(
                "input.cond_type == 'croisement'",
                shiny::selectizeInput("x_vars", shiny::tagList("Variables à croiser (2 ou 3)", aide("Chaque modalité de la nouvelle variable combine une modalité de chaque variable, par exemple « Femme - A dansé ». Pratique quand les variables ont peu de modalités ; sinon, préférez des règles.")),
                                      choices = NULL, multiple = TRUE, width = "100%",
                                      options = list(maxItems = 3, plugins = list("remove_button"))),
                shiny::textInput("x_sep", "Séparateur", value = " - ")
              ),
              bouton_ajout("cond_ajouter")
            ),
            shiny::column(5, shiny::h5("Aperçu"), shiny::tableOutput("cond_apercu"), shiny::tableOutput("cond_regles_n"))
          )
        )
      ),
      # ------------------------------------------------------------ Calculs
      miniUI::miniTabPanel(
        "Calculs", icon = shiny::icon("calculator"),
        miniUI::miniContentPanel(
          shiny::radioButtons("calc_type", NULL, inline = TRUE,
                              choices = c("Formule libre" = "formule", "Calcul conditionnel" = "conditionnel")),
          shiny::fluidRow(
            shiny::column(7,
              shiny::textInput("calc_nom", "Nom de la nouvelle variable", value = "nouvelle_var"),
              shiny::selectizeInput("calc_inserer", "Insérer une variable dans le champ actif", choices = NULL, width = "100%",
                                    options = list(placeholder = "Rechercher une variable...")),
              shiny::radioButtons("calc_cible", NULL, inline = TRUE,
                                  choices = c("dans la formule" = "formule", "dans « si vrai »" = "vrai", "dans « sinon »" = "faux")),
              shiny::conditionalPanel(
                "input.calc_type == 'formule'",
                shiny::textAreaInput("formule", shiny::tagList("Formule", aide(TEXTE_FORMULE)), value = "", width = "100%", rows = 3)
              ),
              shiny::conditionalPanel(
                "input.calc_type == 'conditionnel'",
                shiny::h5("Si", aide("Exemple du cours : SI f14 est égal à 2 (les BD n'ont pas été comptées) ALORS f13_c_1 + f15_c_1, SINON f13_c_1.")),
                ui_condition("k1"),
                shiny::textAreaInput("si_vrai", "Alors (calcul)", value = "", width = "100%", rows = 2),
                shiny::textAreaInput("si_faux", shiny::tagList("Sinon (calcul)", aide("Laissez vide pour que les autres individus aient NA.")), value = "", width = "100%", rows = 2)
              ),
              bouton_ajout("calc_ajouter")
            ),
            shiny::column(5, shiny::h5("Aperçu"), shiny::tableOutput("calc_apercu"))
          )
        )
      ),
      # ------------------------------------------------------------ Grappes
      miniUI::miniTabPanel(
        "Grappes", icon = shiny::icon("layer-group"),
        miniUI::miniContentPanel(
          shiny::fluidRow(
            shiny::column(7,
              shiny::selectizeInput("g_vars", shiny::tagList("Variables de la grappe", aide(TEXTE_GRAPPES)),
                                    choices = NULL, multiple = TRUE, width = "100%",
                                    options = list(plugins = list("remove_button"), placeholder = "Rechercher...")),
              shiny::fluidRow(
                shiny::column(6, shiny::textInput("g_prefixe", NULL, placeholder = "Préfixe, ex : e10")),
                shiny::column(6, shiny::actionButton("g_ajout_prefixe", "Ajouter les variables qui commencent par...", width = "100%"))
              ),
              shiny::fluidRow(
                shiny::column(3, shiny::selectizeInput("g_de", NULL, choices = NULL, options = list(placeholder = "De..."))),
                shiny::column(3, shiny::selectizeInput("g_a", NULL, choices = NULL, options = list(placeholder = "à..."))),
                shiny::column(6, shiny::actionButton("g_ajout_plage", "Ajouter la plage (ordre de la base)", width = "100%"))
              ),
              shiny::radioButtons("g_op", "Opération", choices = c(
                "Compter les variables égales à une valeur" = "compter",
                "Proportion de variables égales à une valeur" = "proportion",
                "Au moins une variable égale à la valeur (Oui/Non)" = "au_moins_un",
                "Aucune variable égale à la valeur (Oui/Non)" = "aucun",
                "Toutes les variables égales à la valeur (Oui/Non)" = "tous",
                "Somme des valeurs" = "somme",
                "Moyenne des valeurs" = "moyenne",
                "Même recodage pour toutes les variables (en série)" = "serie"
              )),
              shiny::conditionalPanel(
                "input.g_op != 'serie'",
                shiny::textInput("g_nom", "Nom de la nouvelle variable", value = "n_genres"),
                shiny::conditionalPanel("['compter','proportion','au_moins_un','aucun','tous'].indexOf(input.g_op) >= 0",
                                        shiny::textInput("g_valeur", "Valeur comptée (1 = oui dans PCF 2018)", value = "1")),
                shiny::conditionalPanel("input.g_op == 'proportion'", shiny::checkboxInput("g_pct", "En pourcentage (× 100)", TRUE)),
                shiny::checkboxInput("g_na", shiny::tagList("Les personnes sans aucune réponse (non concernées) obtiennent NA", aide(TEXTE_NA_GRAPPE)), FALSE)
              ),
              shiny::conditionalPanel(
                "input.g_op == 'serie'",
                shiny::uiOutput("ui_serie"),
                shiny::textInput("s_na", shiny::tagList("Les NA deviennent la modalité :", aide("Dans le cours, les NA des genres de livres deviennent « Non ». Laissez vide pour garder les NA.")), value = ""),
                shiny::textInput("s_suffixe", shiny::tagList("Suffixe des nouvelles variables", aide("Les nouvelles variables s'appellent nom_de_la_variable + suffixe (par exemple a1901_rec). Laissez vide pour remplacer les variables d'origine.")), value = "_rec")
              ),
              bouton_ajout("g_ajouter")
            ),
            shiny::column(5, shiny::h5("Aperçu"), shiny::tableOutput("g_apercu"))
          )
        )
      ),
      # ------------------------------------------------------------ Code
      miniUI::miniTabPanel(
        "Code", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::h5("Opérations ajoutées"),
          shiny::uiOutput("liste_ops"),
          shiny::actionButton("ops_retirer", "Retirer la dernière opération", icon = shiny::icon("minus")),
          shiny::actionButton("ops_vider", "Tout effacer", icon = shiny::icon("trash")),
          shiny::checkboxInput("executer", "Exécuter aussi le code en fermant la fenêtre", value = executer),
          shiny::verbatimTextOutput("code")
        )
      )
    )
  )

  server <- function(input, output, session) {

    # packages cochés dans l'onglet 0. Packages
    pkgs_sel <- shiny::reactive(packages_choisis(input, pk))

    nom_objet <- shiny::reactive(if (!is.null(nom_init)) nom_init else shiny::req(input$objet_name))
    obj <- shiny::reactive(if (!is.null(objet)) objet else get(nom_objet(), envir = .GlobalEnv))
    type <- shiny::reactive(type_source(obj()))

    ops <- shiny::reactiveVal(list())
    shiny::observeEvent(nom_objet(), ops(list()))

    # Les données « courantes » : celles de départ + les opérations déjà ajoutées,
    # pour pouvoir utiliser une variable créée dans une opération suivante.
    courant <- shiny::reactive({
      d <- donnees_source(obj())
      tryCatch(condr_appliquer(d, ops()), error = function(e) d)
    })

    output$type_objet <- shiny::renderUI({
      shiny::p(shiny::icon("circle-check"), sprintf("%s est %s : le code sera adapté automatiquement.", nom_objet(), libelle_source(type())), class = "petit")
    })

    # --- listes de variables (mises à jour quand une opération crée une variable)
    shiny::observe({
      d <- courant()
      ch <- choix_variables(d)
      for (id in c("r1_var", "r2_var", "r3_var", "k1_var", "calc_inserer", "g_de", "g_a")) {
        shiny::updateSelectizeInput(session, id, choices = c("", ch), selected = shiny::isolate(input[[id]]), server = TRUE)
      }
      for (id in c("x_vars", "g_vars")) {
        shiny::updateSelectizeInput(session, id, choices = ch, selected = shiny::isolate(input[[id]]), server = TRUE)
      }
    })
    for (p in c("r1", "r2", "r3", "k1")) local({
      prefixe <- p
      shiny::observeEvent(input[[paste0(prefixe, "_var")]], {
        v <- input[[paste0(prefixe, "_var")]]
        vals <- if (nzchar(v) && v %in% names(courant())) valeurs_proposees(courant()[[v]]) else character(0)
        shiny::updateSelectizeInput(session, paste0(prefixe, "_val"), choices = vals, selected = character(0))
      })
    })
    condition_de <- function(prefixe) {
      v <- input[[paste0(prefixe, "_var")]]
      if (is.null(v) || !nzchar(v) || !v %in% names(courant())) return(NULL)
      cond_txt(v, input[[paste0(prefixe, "_op")]], input[[paste0(prefixe, "_val")]], numerique = is.numeric(courant()[[v]]))
    }

    # ================================================================ Conditions
    regles <- shiny::reactiveVal(list())
    shiny::observeEvent(input$r_ajouter, {
      r <- regle_txt(list(condition_de("r1"), condition_de("r2"), condition_de("r3")), input$r_lien, trimws(input$r_resultat))
      if (is.null(r)) {
        shiny::showNotification("Il faut au moins un critère complet et une modalité.", type = "warning")
      } else {
        regles(c(regles(), list(r)))
        shiny::updateTextInput(session, "r_resultat", value = "")
      }
    })
    shiny::observeEvent(input$r_retirer, if (length(regles()) > 0) regles(regles()[-length(regles())]))

    output$liste_regles <- shiny::renderUI({
      r <- regles()
      if (length(r) == 0) return(shiny::p("Aucune règle pour l'instant.", class = "petit"))
      lapply(seq_along(r), function(i) shiny::div(class = "regle", sprintf("%d. SI %s  →  « %s »", i, r[[i]]$condition, r[[i]]$resultat)))
    })

    op_cond <- shiny::reactive({
      nom <- trimws(input$cond_nom)
      if (!nzchar(nom)) return(NULL)
      if (input$cond_type == "regles") {
        op_regles(nom, regles(), trimws(input$r_defaut), isTRUE(input$r_facteur))
      } else {
        d <- courant()
        lab <- input$x_vars[vapply(input$x_vars, function(v) !is.null(attr(d[[v]], "labels", exact = TRUE)), logical(1))]
        op_croisement(nom, input$x_vars, lab, input$x_sep)
      }
    })

    apercu <- function(op) {
      if (is.null(op)) return(data.frame(Message = "Opération incomplète."))
      res <- tryCatch(condr_appliquer(courant(), list(op)), error = function(e) structure(conditionMessage(e), class = "err"))
      if (inherits(res, "err")) return(data.frame(Erreur = as.character(res)))
      if (!is.null(op$nom)) return(resume_variable(res[[op$nom]]))
      nouvelles <- setdiff(names(res), names(courant()))
      cible <- if (length(nouvelles) > 0) nouvelles[1] else input$g_vars[1]
      cbind(Variable = cible, resume_variable(res[[cible]]))
    }
    output$cond_apercu <- shiny::renderTable(apercu(op_cond()), spacing = "xs")

    # nombre d'individus classés par chaque règle (une règle à 0 est masquée par les précédentes)
    output$cond_regles_n <- shiny::renderTable({
      r <- regles()
      if (input$cond_type != "regles" || length(r) == 0) return(NULL)
      d <- courant()
      deja <- rep(FALSE, nrow(d))
      n <- integer(length(r))
      for (i in seq_along(r)) {
        ok <- tryCatch(condr_appliquer(d, list(list(nom = ".cond", expr = r[[i]]$condition)))$.cond, error = function(e) rep(FALSE, nrow(d)))
        ok <- !is.na(ok) & ok
        n[i] <- sum(ok & !deja)
        deja <- deja | ok
      }
      data.frame(Règle = seq_along(r), Modalité = vapply(r, `[[`, "", "resultat"), `Individus classés` = n,
                 Remarque = ifelse(n == 0, "aucun individu : règle jamais vraie ou masquée par une règle précédente", ""),
                 check.names = FALSE)
    }, spacing = "xs")

    shiny::observeEvent(input$cond_ajouter, {
      op <- op_cond()
      if (is.null(op)) return(shiny::showNotification("Opération incomplète.", type = "warning"))
      ops(c(ops(), list(op)))
      regles(list())
      shiny::showNotification(paste("Ajouté :", op$titre), type = "message")
    })

    # ================================================================ Calculs
    shiny::observeEvent(input$calc_inserer, {
      v <- input$calc_inserer
      if (is.null(v) || !nzchar(v)) return()
      champ <- switch(input$calc_cible, formule = "formule", vrai = "si_vrai", faux = "si_faux")
      actuel <- input[[champ]]
      shiny::updateTextAreaInput(session, champ, value = trimws(paste(actuel, bt(v))))
      shiny::updateSelectizeInput(session, "calc_inserer", selected = "")
    })

    op_calc <- shiny::reactive({
      nom <- trimws(input$calc_nom)
      if (!nzchar(nom)) return(NULL)
      if (input$calc_type == "formule") op_formule(nom, input$formule)
      else op_calcul_conditionnel(nom, condition_de("k1"), input$si_vrai, input$si_faux)
    })
    output$calc_apercu <- shiny::renderTable(apercu(op_calc()), spacing = "xs")
    shiny::observeEvent(input$calc_ajouter, {
      op <- op_calc()
      if (is.null(op)) return(shiny::showNotification("Opération incomplète.", type = "warning"))
      ops(c(ops(), list(op)))
      shiny::showNotification(paste("Ajouté :", op$titre), type = "message")
    })

    # ================================================================ Grappes
    shiny::observeEvent(input$g_ajout_prefixe, {
      p <- trimws(input$g_prefixe)
      if (!nzchar(p)) return()
      nv <- names(courant())[startsWith(names(courant()), p)]
      shiny::updateSelectizeInput(session, "g_vars", choices = choix_variables(courant()),
                                  selected = unique(c(input$g_vars, nv)), server = TRUE)
    })
    shiny::observeEvent(input$g_ajout_plage, {
      noms <- names(courant())
      i <- match(input$g_de, noms); j <- match(input$g_a, noms)
      if (is.na(i) || is.na(j)) return()
      shiny::updateSelectizeInput(session, "g_vars", choices = choix_variables(courant()),
                                  selected = unique(c(input$g_vars, noms[min(i, j):max(i, j)])), server = TRUE)
    })

    valeurs_grappe <- shiny::reactive({
      d <- courant()
      vars <- input$g_vars
      if (length(vars) == 0) return(character(0))
      v <- unique(unlist(lapply(vars, function(x) as.character(unique(d[[x]][!is.na(d[[x]])])))))
      if (length(v) > 20) return(NULL)
      sort(v)
    })
    output$ui_serie <- shiny::renderUI({
      v <- valeurs_grappe()
      if (is.null(v)) return(shiny::p("Ces variables ont plus de 20 valeurs différentes : le recodage en série est fait pour des variables à quelques modalités.", class = "petit"))
      if (length(v) == 0) return(shiny::p("Choisissez d'abord les variables.", class = "petit"))
      shiny::tagList(
        shiny::h5("Nouveaux intitulés", aide("Appliqués à toutes les variables de la grappe. Même intitulé pour regrouper, intitulé vide pour transformer en NA.")),
        lapply(seq_along(v), function(j) {
          defaut <- if (identical(v, c("0", "1"))) c("Non", "Oui")[j] else v[j]
          shiny::fluidRow(
            shiny::column(4, shiny::span(v[j])),
            shiny::column(8, shiny::textInput(paste0("s_val_", j), NULL, value = shiny::isolate(if (is.null(input[[paste0("s_val_", j)]])) defaut else input[[paste0("s_val_", j)]])))
          )
        })
      )
    })

    op_grappe_courante <- shiny::reactive({
      vars <- input$g_vars
      if (length(vars) == 0) return(NULL)
      if (input$g_op == "serie") {
        v <- valeurs_grappe()
        if (is.null(v) || length(v) == 0) return(NULL)
        corr <- stats::setNames(vapply(seq_along(v), function(j) {
          x <- input[[paste0("s_val_", j)]]
          if (is.null(x)) v[j] else trimws(x)
        }, character(1)), v)
        return(op_serie(vars, corr, trimws(input$s_na), trimws(input$s_suffixe)))
      }
      nom <- trimws(input$g_nom)
      if (!nzchar(nom)) return(NULL)
      d <- courant()
      numerique <- all(vapply(vars, function(x) is.numeric(d[[x]]), logical(1)))
      op_grappe(nom, vars, input$g_op, valeur = trimws(input$g_valeur), numerique = numerique,
                na_si_tout_na = isTRUE(input$g_na), pourcentage = isTRUE(input$g_pct))
    })
    output$g_apercu <- shiny::renderTable(apercu(op_grappe_courante()), spacing = "xs")
    shiny::observeEvent(input$g_ajouter, {
      op <- op_grappe_courante()
      if (is.null(op)) return(shiny::showNotification("Opération incomplète : choisissez au moins deux variables.", type = "warning"))
      ops(c(ops(), list(op)))
      shiny::showNotification(paste("Ajouté :", op$titre), type = "message")
    })

    # ================================================================ Code
    output$liste_ops <- shiny::renderUI({
      o <- ops()
      if (length(o) == 0) return(shiny::p("Aucune opération : configurez-en une dans un onglet, puis cliquez sur « Ajouter au code ».", class = "petit"))
      shiny::tags$ol(lapply(o, function(x) shiny::tags$li(x$titre)))
    })
    shiny::observeEvent(input$ops_retirer, if (length(ops()) > 0) ops(ops()[-length(ops())]))
    shiny::observeEvent(input$ops_vider, ops(list()))

    code <- shiny::reactive(condr_code(nom_objet(), type(), ops()))
    output$code <- shiny::renderText(fusionner_code(code(), pkgs_sel()))

    shiny::observeEvent(input$done, {
      brut <- code()
      valide <- length(ops()) > 0
      pk_sel <- pkgs_sel()
      charger_packages(pk_sel)
      # code complet ; si rien n'a été choisi, seulement le chargement des packages
      txt <- if (valide) fusionner_code(brut, pk_sel) else code_packages(pk_sel)
      if (nzchar(txt)) inserer_code(txt)
      if (valide && isTRUE(input$executer)) {
        if (!"package:dplyr" %in% search()) {
          message("Le code a été inséré mais pas exécuté : chargez d'abord le tidyverse (library(tidyverse)), ou cochez-le dans l'onglet 0. Packages.")
        } else {
          executer_code(txt)
        }
      }
      shiny::stopApp(invisible(txt))
    })
    shiny::observeEvent(input$cancel, shiny::stopApp(invisible(NULL)))
  }

  shiny::runGadget(ui, server, viewer = viewer_pcf("CondR"), stopOnCancel = FALSE)
}

#' Version « Addins » de CondR()
#' @export
CondR_addin <- function() CondR()
