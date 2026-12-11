# EasyR 0.6.0

## Nouveautés

- **Page « 0. Packages » dans les sept applications.** Chaque application s'ouvre sur la question « Voulez-vous charger les packages nécessaires à la fonction ? ». Les packages qui ne sont pas encore chargés sont cochés automatiquement ; ceux qui sont déjà chargés sont décochés ; ceux qui ne sont pas installés affichent la commande `install.packages()`. En cliquant sur Terminé, les packages cochés sont chargés et les lignes `library()` sont ajoutées en tête du code, sans doublon (`R/utils_packages.R`).
- **`BaseR()` propose les bases du projet.** Lancé sans base, `BaseR()` cherche les fichiers `.rdata`, `.rda`, `.rds`, `.csv`, `.xlsx`, `.xls`, `.sav`, `.dta` et `.sas7bdat` dans le dossier du projet et ses sous-dossiers (trois niveaux, sans les dossiers cachés), propose le plus gros par défaut, permet de choisir la base dans un `.rdata` qui en contient plusieurs, et ajoute le code d'import en tête du code généré (`load()` puis `d <- tt`, `read_csv2()`, `readxl::read_excel()`, `haven::read_sav()`...). Le premier onglet de BaseR devient « 0. Démarrage » (base de départ et packages).
- Deux nouvelles fonctions exportées, utilisables dans la console : `fichiers_donnees()` et `code_import()` (`R/utils_import.R`).

## Changements

- Les messages « chargez d'abord le tidyverse » renvoient vers l'onglet 0.
- `DESCRIPTION`, README et scripts d'installation pointent vers le dépôt renommé `B-Bailly/EasyR`.

# EasyR 0.5.2

## Corrections

- `TabR()` : le tableau ne s'affichait plus dès qu'un intitulé de variable était rempli (erreur « unrecognized value of 'save' »), donc toujours avec une base étiquetée. Le code appelait `q()` au lieu de `guill()` pour mettre les intitulés entre guillemets (`R/TabR_code.R`).
- `RegR()` : en régression logistique pondérée sur une base de données, `glm()` ne convergeait pas avec les poids bruts de PCF 2018 (plusieurs milliers) et tous les odds ratios valaient 0. Les poids sont maintenant divisés par leur moyenne (`weights = pond / mean(pond)`), ce qui ne change pas les estimations (`R/RegR_code.R`).

## Distribution

- EasyR s'installe depuis GitHub avec `remotes::install_github()`. Les scripts `packages_EasyR.R` et `installer_EasyR.R` sont dans `outils/`.

# EasyR 0.5.1

- Version distribuée sous forme de dossier à installer avec `remotes::install_local()`.
