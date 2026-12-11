# =============================================================================
# installer_EasyR.R
# Installe (ou met à jour) EasyR depuis GitHub. Une connexion internet est
# nécessaire. Le script peut être relancé sans risque.
# =============================================================================

# 1. Installer les packages dont EasyR a besoin --------------------------------
source("https://raw.githubusercontent.com/B-Bailly/EasyR/main/outils/packages_EasyR.R")

# 2. Installer EasyR depuis GitHub ---------------------------------------------
# force = TRUE : réinstalle même si une version est déjà installée
remotes::install_github("B-Bailly/EasyR", force = TRUE, upgrade = "never")

# 3. Vérifier l'installation ---------------------------------------------------
library(EasyR)
packageVersion("EasyR")

# 4. Utilisation ---------------------------------------------------------------
# Les applications sont dans le menu « Addins » de RStudio, ou s'appellent
# directement, après avoir chargé le tidyverse et les données :
#
#   library(tidyverse)
#   library(EasyR)
#   load("Data/pcf18.rdata")
#   d <- tt
#
#   BaseR(d)    # construire une base de travail (ou un design pondéré)
#   RecodeR(d)  # recoder des variables à la chaîne
#   CondR(d)    # recodages avancés : conditions, calculs, grappes de variables
#   TabR(d)     # tableaux gtsummary, avec aperçu et exports
#   RegR(d)     # régressions linéaire et logistique
#   GeomR(d)    # ACM, ACM spécifique, AFC, ACP
#   ClassR(d)   # classification ascendante hiérarchique
#
# Toutes acceptent aussi un design pondéré : RecodeR(dw), TabR(dw)...

# Sans accès à GitHub (salle informatique filtrée...) : télécharger l'archive
# du dépôt (bouton « Code » > « Download ZIP »), la décompresser, puis :
# remotes::install_local("chemin/vers/EasyR-main", force = TRUE, upgrade = "never")
