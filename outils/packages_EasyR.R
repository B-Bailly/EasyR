# =============================================================================
# packages_EasyR.R
# Installe tous les packages utilisés par EasyR (et par les cours).
# Seuls les packages absents sont installés : le script peut être relancé
# sans risque. Une connexion internet est nécessaire.
# =============================================================================

packages_EasyR <- c(
  # --- Indispensables au fonctionnement des applications
  "shiny",       # les interfaces graphiques
  "miniUI",      # la mise en page à onglets (comme irec() de questionr)
  "rstudioapi",  # insérer le code généré dans le script ouvert dans RStudio
  "remotes",     # installer EasyR depuis GitHub

  # --- Manipulation des données (le code généré utilise le tidyverse)
  "tidyverse",   # dplyr, forcats, tidyr, ggplot2, readr, stringr, tibble...
  "questionr",   # freq(), rprop(), irec()... utilisés dans les cours
  "labelled",    # étiquettes de variables et de valeurs (to_factor, unlabelled)

  # --- Données pondérées
  "survey",      # svydesign(), svytable(), svyglm()...
  "srvyr",       # designs compatibles avec la syntaxe du tidyverse (mutate, filter...)

  # --- Tableaux et graphiques
  "gtsummary",   # tbl_summary(), tbl_svysummary(), tbl_regression()
  "gt",          # rendu des tableaux (aperçu de TabR, exports html, png, pdf)
  "ggstats",     # ggcoef_model(), stat_prop, ggsurvey()

  # --- Régressions
  "car",         # vif() : contrôle de la multicolinéarité
  "guideR",      # step_with_na(), plot_inertia_from_tree(), long_to_seq()...

  # --- Analyses géométriques et CAH
  "FactoMineR",  # MCA(), CA(), PCA()
  "factoextra",  # fviz_eig(), fviz_contrib(), fviz_mca_var()...
  "explor",      # exploration interactive des résultats
  "GDAtools",    # speMCA(), modif.rate(), ggcloud_indiv(), ggadd_chulls()...

  # --- Exports de tableaux (TabR)
  "flextable",   # export Word (.docx)
  "huxtable",    # export Excel (.xlsx)...
  "openxlsx",    # ... avec openxlsx
  "webshot2"     # export image (.png) et pdf : nécessite aussi Chrome ou Edge
)

a_installer <- setdiff(packages_EasyR, rownames(installed.packages()))

if (length(a_installer) > 0) {
  message("Installation de ", length(a_installer), " package(s) : ", paste(a_installer, collapse = ", "))
  install.packages(a_installer)
} else {
  message("Tous les packages nécessaires à EasyR sont déjà installés.")
}

# Vérification : les packages qui n'ont pas pu être installés
manquants <- setdiff(packages_EasyR, rownames(installed.packages()))
if (length(manquants) > 0) {
  warning("Ces packages n'ont pas pu être installés : ", paste(manquants, collapse = ", "),
          ". Relancez le script, ou installez-les à la main avec install.packages().")
}
