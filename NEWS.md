# EasyR 0.5.2

## Corrections

- `TabR()` : le tableau ne s'affichait plus dès qu'un intitulé de variable était rempli (erreur « unrecognized value of 'save' »), donc toujours avec une base étiquetée. Le code appelait `q()` au lieu de `guill()` pour mettre les intitulés entre guillemets (`R/TabR_code.R`).
- `RegR()` : en régression logistique pondérée sur une base de données, `glm()` ne convergeait pas avec les poids bruts de PCF 2018 (plusieurs milliers) et tous les odds ratios valaient 0. Les poids sont maintenant divisés par leur moyenne (`weights = pond / mean(pond)`), ce qui ne change pas les estimations (`R/RegR_code.R`).

## Distribution

- EasyR s'installe depuis GitHub avec `remotes::install_github()`. Les scripts `packages_EasyR.R` et `installer_EasyR.R` sont dans `outils/`.

# EasyR 0.5.1

- Version distribuée sous forme de dossier à installer avec `remotes::install_local()`.
