# `EasyR` : des interfaces clic-bouton pour l'analyse d'enquêtes

Le package contient sept applications. Sur le modèle de `questionr::irec()`, chacune ouvre une fenêtre à onglets et **écrit le code R** correspondant aux choix de l'utilisateur. Toutes sont aussi accessibles depuis le menu **Addins** de RStudio.

| Fonction | Rôle | Fonctionne sur |
|---|---|---|
| `BaseR()` | Construire une base de travail : sélectionner, décrire, mettre au bon format, renommer ; obtenir une base ou un design pondéré | une base |
| `RecodeR()` | Recoder des variables à la chaîne | une base **ou** un design (`survey` ou `srvyr`), détecté automatiquement |
| `RegR()` | Régression linéaire ou logistique (choisie automatiquement), avec les fonctions du cours | une base **ou** un design |
| `GeomR()` | ACM, ACM spécifique, AFC ou ACP | une base **ou** un design |
| `ClassR()` | Classification ascendante hiérarchique (démarche du cours 12) | une base **ou** un design |
| `CondR()` | Recodages avancés : conditions, calculs, grappes de variables | une base **ou** un design |
| `TabR()` | Tableaux gtsummary avec aperçu en temps réel et exports | une base **ou** un design |

# 0. Commun aux sept applications : la page « Packages »

Chaque application s'ouvre sur une première page qui pose la question : **« Voulez-vous charger les packages nécessaires à la fonction ? »**

- La page liste les packages dont le code de l'application a besoin, avec, pour chacun, une ligne qui dit à quoi il sert.
- Les packages **qui ne sont pas encore chargés sont cochés automatiquement** ; ceux qui le sont déjà sont décochés et marqués « déjà chargé ».
- Un package **qui n'est pas installé** n'a pas de case : la page affiche la commande `install.packages()` à lancer.
- En cliquant sur **Terminé**, les packages cochés sont **chargés** (`library()`), et les lignes `library()` correspondantes sont **ajoutées en tête du code** inséré dans le script. Les `library()` que le code contenait déjà pour ces packages ne sont pas répétées.
- Si l'on ferme avec Terminé sans avoir rien fait d'autre, seules les lignes `library()` sont insérées : c'est aussi une façon rapide de charger les packages d'une séance.

| Application | Packages proposés |
|---|---|
| `BaseR()` | tidyverse (le reste de son code utilise `labelled::`, `survey::`, `srvyr::`) |
| `RecodeR()`, `CondR()` | tidyverse |
| `TabR()` | tidyverse, gtsummary |
| `RegR()` | tidyverse, gtsummary, ggstats, car, guideR |
| `GeomR()` | tidyverse, FactoMineR, factoextra, GDAtools, explor |
| `ClassR()` | tidyverse, FactoMineR, GDAtools, guideR, gtsummary, survey |

Sur un design pondéré (ou s'il y en a un dans l'environnement), survey (et srvyr pour un design srvyr) s'ajoute à la liste.

Le code de cette page est dans `R/utils_packages.R` : la liste des packages de chaque application est dans `packages_fonction()`, le texte qui explique chaque package dans `PACKAGES_ROLES`.

# 1. `BaseR()` : construire une base de travail

## Ce que fait l'application

| Onglet | Ce qu'on y fait |
|---|---|
| 0. Démarrage | Choisir la base de départ, puis les packages à charger (voir ci-dessus). Si `BaseR()` est lancé sans base, l'application **cherche les fichiers de données dans le dossier du projet et ses sous-dossiers** (`.rdata`, `.rda`, `.rds`, `.csv`, `.xlsx`, `.xls`, `.sav`, `.dta`, `.sas7bdat`) et propose directement de l'importer : le plus gros fichier est choisi par défaut, et pour un `.rdata` qui contient plusieurs bases, une liste permet de choisir la bonne. On choisit aussi le nom de la base dans R (`d` par défaut). La page affiche le nombre de lignes et de variables, et le **code d'import**, qui est ajouté en tête du code généré. On peut aussi partir d'une base déjà chargée dans R. |
| 1. Variables | Chercher des variables par leur nom **ou leur intitulé** (si la base est étiquetée avec `labelled`), les sélectionner, voir pour chacune son format, son nombre de valeurs différentes, son % de NA, et sa distribution (tri à plat ou indicateurs, avec un petit graphique). |
| 2. Formats | Pour chaque variable, choisir `garder`, `numeric`, `factor` ou `character`. Par défaut, rien n'est modifié ; une **suggestion** est affichée, avec sa justification, et un bouton applique toutes les suggestions d'un coup. Une bulle d'aide (i) explique les formats. |
| 3. Noms | Renommer les variables, avec une alerte en cas de doublon ou de caractères spéciaux. |
| 4. Sortie | Choisir entre une **base de données** (data frame) et un **design pondéré** (`survey` ou `srvyr`), avec la variable de pondération (pré-remplie avec `pond` si elle existe). |
| 5. Code | Le code généré, mis à jour à chaque clic. **Terminé** l'insère dans le script, et (case cochée par défaut) l'exécute. |

Exemple de code produit :

```r
## Base de travail créée avec BaseR() (nécessite library(tidyverse))
d2 <- d |>
  select(
    age, sexe, b2, a1911, pond
  ) |>
  mutate(
    sexe = as.factor(sexe),
    a1911 = as.factor(a1911)
  ) |>
  rename(
    freqjv = b2,
    photo = a1911
  )

## Design pondéré (survey)
dw <- survey::svydesign(ids = ~1, data = d2, weights = ~pond)
```

### Comment la suggestion de format est construite

C'est la règle qui répond à ton point de vigilance (des variables catégorielles codées 1, 2, 3...). Elle est dans `R/BaseR_meta.R` :

- **variable avec étiquettes de valeurs** (`labelled`) : catégorielle, conversion avec `to_factor()` ;
- **numérique, avec au plus 12 valeurs entières différentes** : probablement des codes de modalités, d'où une suggestion `factor` et le message « vérifiez dans le dictionnaire des codes » ;
- **texte qui ne contient que des nombres** : beaucoup de valeurs (plus de 15), `numeric` (variable continue mal importée) ; peu de valeurs, `factor` (codes) ;
- **facteur dont les niveaux sont des nombres** : `numeric`, en générant `as.numeric(as.character(x))` et non `as.numeric(x)`, qui renverrait les numéros des niveaux (le piège du cours 2) ;
- sinon, `garder`.

La suggestion n'est **jamais appliquée automatiquement** : elle s'affiche, et c'est l'utilisateur qui décide.

## Installer et lancer

```r
source("https://raw.githubusercontent.com/B-Bailly/EasyR/main/outils/packages_EasyR.R")
remotes::install_github("B-Bailly/EasyR")
```

Ensuite, dans un projet RStudio qui contient les données (par exemple `Data/pcf18.rdata`) :

```r
library(EasyR)
BaseR()
```

`BaseR()` propose d'importer `Data/pcf18.rdata` et de charger le tidyverse. Le code inséré dans le script commence alors par :

```r
## Packages nécessaires
library(tidyverse)

## Import des données
load("Data/pcf18.rdata")
d <- tt
```

On peut toujours lancer `BaseR(d)` sur une base déjà chargée. Les applications sont aussi dans le menu **Addins** de RStudio.

Les fonctions d'import se testent dans la console :

```r
fichiers_donnees()                                    # les fichiers de données du projet
cat(code_import("Data/pcf18.rdata", nom = "d", objet = "tt"))
```

## Comment c'est construit

### Trois fichiers, trois rôles

```
EasyR/
├── DESCRIPTION              # carte d'identité du package (nom, dépendances)
├── NAMESPACE                # les fonctions accessibles à l'utilisateur
├── R/
│   ├── BaseR_meta.R         # décrire une variable, suggérer un format   (pas de shiny)
│   ├── BaseR_code.R         # écrire le code à partir des choix           (pas de shiny)
│   ├── BaseR.R              # l'interface : onglets, boutons, réactivité  (shiny)
│   ├── utils_import.R       # trouver et importer les fichiers du projet  (pas de shiny)
│   └── utils_packages.R     # la page « Packages », commune aux applications
└── inst/rstudio/addins.dcf  # l'inscription dans le menu Addins
```

Le principe est de **séparer la logique de l'interface**. `BaseR_meta()` et `BaseR_code()` sont des fonctions R ordinaires, du même type que celles que tu écris déjà. On peut les tester dans la console, sans ouvrir de fenêtre :

```r
BaseR_meta(d$b2)        # format, NA, valeurs différentes, suggestion et sa raison

cat(BaseR_code(
  data_name = "d",
  vars = c("age", "sexe", "b2"),
  formats = c(sexe = "factor", b2 = "factor"),
  new_names = c(b2 = "freqjv"),
  sortie = "survey", poids = "pond"
))
```

Si le code généré est faux, c'est là qu'on corrige, sans toucher à l'interface. L'interface (`BaseR.R`) ne fait que recueillir les clics et les passer à ces deux fonctions.

### La réactivité, en une phrase

Dans `BaseR.R`, `code <- reactive({ BaseR_code(...) })` déclare que le code **dépend** des choix (variables, formats, noms, sortie). Comme dans un tableur, dès qu'un choix change, Shiny recalcule le code et met à jour l'onglet 5. On ne programme pas « quand on clique, faire ceci » : on déclare ce qui dépend de quoi.

### Les choix faits pour les ordinateurs peu puissants

- **Aucune copie de la base** : l'application lit la base de l'environnement sans la dupliquer. Une base importée depuis un fichier n'est lue qu'une fois, en exécutant le code d'import lui-même (ce que l'on voit est donc exactement ce que donnera le code).
- **La recherche des fichiers** se limite à trois niveaux de sous-dossiers et ignore les dossiers cachés ou techniques (`renv`, `_book`...). Si aucun projet n'est ouvert (répertoire de travail = dossier personnel), seul le premier niveau est parcouru.
- **La recherche ne lit que les noms et les intitulés** des 500 à 2000 variables, ce qui est instantané. La liste est servie par le serveur (`updateSelectizeInput(server = TRUE)`) : le navigateur n'affiche que les résultats de la recherche, pas 2000 lignes.
- **Les descriptions ne sont calculées que pour les variables sélectionnées**, et gardées en mémoire (un « cache ») : revenir sur une variable ne coûte rien.
- **Le graphique d'aperçu** ne concerne qu'une variable à la fois et utilise les graphiques de base de R, plus légers que ggplot2.
- **Les bulles d'aide** utilisent l'attribut HTML `title` : aucune librairie supplémentaire.
- **Dépendances minimales** : `shiny` et `miniUI` (déjà installés avec `questionr`), `rstudioapi` en option.


# 2. `RecodeR()` : recoder à la chaîne

```r
RecodeR(d)   # sur une base de données
RecodeR(dw)  # sur un design pondéré : le code s'adapte tout seul
```

- **Onglet 1** : on choisit les variables à recoder, dans l'ordre.
- **Onglet 2** : les variables défilent une par une (boutons *Précédente* / *Suivante*). Pour chacune, on choisit le nom de la nouvelle variable (par défaut `variable_rec`, comme `irec()`) et le type de recodage :
  - **renommer / regrouper des modalités** : un champ par modalité, avec son effectif. Le même intitulé regroupe des modalités, un intitulé vide les transforme en NA. On peut aussi transformer les NA en modalité (« Non concerné·e ») et choisir l'ordre des modalités, la première servant de référence dans les régressions ;
  - **découper en classes** : bornes proposées à partir des quartiles, noms des classes facultatifs ;
  - **changer seulement le format**.
  
  Un **aperçu** croise l'ancienne et la nouvelle variable. Il est calculé en exécutant le code généré lui-même : ce qu'on voit est exactement ce que donnera le code.
- **Onglet 3** : le code de tous les recodages.

Le code produit dépend de l'objet :

| Objet | Code |
|---|---|
| base de données | `d$freqjv <- d$b2 \|> as.character() \|> fct_recode(...)`, suivi d'un `table()` de vérification (le style du cours) |
| design `survey` | `dw <- update(dw, freqjv = b2 \|> as.character() \|> fct_recode(...), ...)` |
| design `srvyr` | `dw <- dw \|> mutate(freqjv = ...)` |

Si la variable est étiquetée (`labelled`), le recodage part de `labelled::to_factor()`, et les modalités affichées sont les libellés.

# 3. `RegR()` : régressions

- **La famille de régression est choisie automatiquement** : linéaire si la variable à expliquer est continue, logistique si elle a deux modalités (on choisit alors la modalité étudiée). Sinon, l'application demande de recoder d'abord.
- **Les fonctions dépendent de l'objet** : `lm()` / `glm()` pour une base (avec une variable de pondération facultative, `pond` proposée par défaut), `svyglm()` pour un design, avec `quasibinomial` en logistique, comme dans le cours.
- **Onglet 2** : pour chaque variable explicative, catégorielle ou continue, et sa modalité de référence (le code ajoute les `fct_relevel()` correspondants).
- **Onglet 3** : options du cours, chacune avec une bulle d'aide : analyse bivariée préalable (`tbl_summary()` / `tbl_svysummary()` + `add_p()`), `ggcoef_model()`, `vif()`, réduction par `step()`. Quand des variables ont des NA, ou sur un design, c'est `step_with_na()` de guideR qui est utilisée.
- **Onglet 4** : le bouton *Estimer* calcule le modèle et affiche le tableau (`tbl_regression()`, odds ratios en logistique), le graphique et la multicolinéarité. Le calcul se fait dans un environnement séparé : vos objets ne sont pas modifiés.

# 4. `GeomR()` : analyses factorielles

- **ACM** : `MCA()`, variables supplémentaires placées en premier (comme dans le cours), poids dans `row.w`. Le code contient `fviz_eig()`, `modif.rate()`, `fviz_contrib()` pour les axes 1 et 2, le plan des modalités et le nuage des individus.
- **ACM spécifique** : `speMCA()` de GDAtools. On choisit dans une liste les modalités à exclure du calcul (NSP, refus, modalités rares) ; les variables supplémentaires sont projetées avec `ggadd_supvar()`.
- **AFC** : tableau croisé (pondéré avec `xtabs()` si besoin), puis `CA()` et `fviz_ca_biplot()`.
- **ACP** : `PCA()` sur des variables quantitatives, avec la case **« Centrer et réduire »** (`scale.unit`). Vous l'aviez demandée pour l'AFC, mais centrer et réduire n'a de sens que pour des variables quantitatives, donc en ACP. En AFC et en ACM, on travaille sur des effectifs, qu'on ne centre-réduit pas. Une bulle d'aide l'explique dans l'application.
- L'application signale les **modalités actives rares** (moins de 5 %) et les incohérences (variable à la fois active et supplémentaire, moins de 3 variables actives).
- Sur un design, les poids sont récupérés automatiquement avec `weights(dw)`, sur exactement les mêmes lignes que les données après `drop_na()`.
- `explor()` est écrit en commentaire à la fin du code : il ouvre sa propre fenêtre et doit être lancé dans la console, une fois l'application fermée.

# 5. `CondR()` : recodages avancés

```r
CondR(d)
```

L'application crée de nouvelles variables par **opérations successives** : chaque opération se configure dans un onglet, puis s'ajoute au code avec le bouton *Ajouter au code*. Une variable créée par une opération peut être utilisée dans les suivantes. L'onglet *Code* liste les opérations, et permet de retirer la dernière ou de tout effacer.

**Onglet Conditions**
- **Règles « si... alors... »** (`case_when`) : chaque règle combine jusqu'à 3 critères (variable, opérateur, valeur(s)), reliés par ET ou OU, et donne une modalité. On ajoute les règles une à une, puis on choisit la valeur par défaut. Les parenthèses sont écrites automatiquement : l'erreur du cours 2 ne peut pas se produire. Un tableau indique combien d'individus chaque règle classe, et **signale les règles qui ne classent personne** (jamais vraies, ou masquées par une règle précédente). Par défaut, le résultat est un facteur dont les modalités suivent l'ordre des règles.
- **Croiser des variables** (`paste`) : 2 ou 3 variables, avec le séparateur de son choix.

Pour une variable étiquetée (labelled), les valeurs proposées sont les codes, accompagnés de leur libellé (« Femme (2) »).

**Onglet Calculs**
- **Formule libre** : `age - a20_musique` (ancienneté de la pratique), `2018 - age`... Une liste permet d'insérer les noms de variables sans faute de frappe.
- **Calcul conditionnel** : SI une condition ALORS un calcul, SINON un autre. C'est le cas de `n_livres` dans les cours 6 et 10 (SI `f14` = 2 ALORS `f13_c_1 + f15_c_1` SINON `f13_c_1`).

**Onglet Grappes**
- Sélection des variables une à une, **par préfixe** (« e10 » pour les genres musicaux) ou **par plage** (de `a1901` à `a1913`, dans l'ordre de la base).
- Opérations :
  - **compter** les variables égales à une valeur (`n_musique`, `n_TV`, avec `rowSums(pick(...) == 1)`) ;
  - leur **proportion** parmi les réponses ;
  - **somme** ou **moyenne** des valeurs ;
  - **au moins un / aucun / tous** (`if_any` / `if_all`, résultat Oui/Non) ;
  - **même recodage pour toutes les variables** (`across`), par exemple 0/1 en Non/Oui avec les NA en « Non », comme dans les cours 3, 11 et 12.
- Une case transforme en **NA** le résultat des personnes qui n'ont répondu à aucune des questions, au lieu de 0. C'est le problème des questions filtres : avec `na.rm = TRUE` seul, une personne à qui on n'a pas posé la question compte comme « aucun genre ».

**Sur un design**, le code commence par `dw <- srvyr::as_survey(dw)`, puis utilise `mutate()` : `update()` de survey ne connaît pas `pick()`, `across()` ni `if_any()`. Le design converti reste utilisable avec toutes les fonctions de survey et de gtsummary.

L'aperçu de chaque opération est calculé en exécutant le code généré lui-même, comme dans `RecodeR()`.

# 6. `TabR()` : tableaux gtsummary

```r
TabR(d)   # tbl_summary()
TabR(dw)  # tbl_svysummary(), résultats pondérés
```

**Onglet Tableau** : les options à gauche, et à droite l'**aperçu du tableau, mis à jour à chaque modification**. Le tableau est recalculé une seconde après la dernière modification, pour ne pas le relancer à chaque lettre tapée. Sur un ordinateur lent, on peut décocher la mise à jour automatique et utiliser le bouton *Actualiser*.

- **Variables** : variables en lignes, variable en colonnes facultative (sinon, tri à plat).
- **Statistiques** : modèles pour les variables catégorielles (« % (effectif) », « effectif (%) »...) et continues (moyenne et écart-type, médiane et quartiles...), présentation sur plusieurs lignes (`continuous2`), décimales des pourcentages et des statistiques continues (le code attribue automatiquement 0 décimale aux effectifs), pourcentages en ligne, en colonne ou sur le total, tri des modalités par fréquence.
- **Sur un design** : case « effectifs non pondérés », cochée par défaut. `{n}` devient alors `{n_unweighted}`, dans les cases comme dans les en-têtes.
- **Valeurs manquantes** : ne pas afficher, afficher s'il y en a, toujours afficher, avec leur intitulé.
- **Ajouts** : p-values (`add_p()`, avec l'option de p-value simulée de votre mémo sur une base de données), colonne Ensemble, intervalles de confiance (`add_ci()`), `add_n()`, effectifs dans les en-têtes, intitulés en gras, modalités en italique.
- **Titre et notes** : titre, sous-titre, lecture, champ et source. Les mots « Lecture : », « Champ : » et « Source : » sont ajoutés automatiquement.

**Onglet Intitulés** : un champ par variable. L'étiquette `labelled` est proposée par défaut.

**Onglet Exports et code** : les formats à inclure, le dossier (`Sorties` par défaut, créé s'il n'existe pas) et le nom des fichiers. Chaque format garde le titre et les notes :

| Format | Code produit | Packages nécessaires |
|---|---|---|
| Word | `as_flex_table()` + `set_caption()` + `add_footer_lines()` + `save_as_docx()` | flextable |
| Excel | `as_hux_table()` + `set_caption()` + `add_footnote()` + `quick_xlsx()` | huxtable, openxlsx |
| Image png | `as_gt()` + `tab_header()` + `tab_source_note()` + `gtsave()` | gt, webshot2, et Chrome ou Edge |
| Page web | idem, en `.html` | gt |
| PDF | idem, en `.pdf` | gt, webshot2, et Chrome ou Edge |

L'aperçu est produit par le code généré lui-même (le tableau gt avec son titre et ses notes) : ce qu'on voit est ce qu'on obtiendra en html, en png ou en pdf. Word et Excel ont leur propre mise en forme, très proche.

# 7. `ClassR()` : classification ascendante hiérarchique

Reprend exactement la démarche du cours 12, et seulement elle :

1. **Données** : classer à partir des coordonnées d'une **ACM** (variables actives qualitatives et variables supplémentaires, comme dans le cours) ou directement à partir de **variables quantitatives** (avec la case centrer-réduire). L'application estime la mémoire nécessaire à la matrice des distances et prévient si elle dépasse ce qu'un ordinateur ordinaire supporte.
2. **Arbre** : nombre d'axes de l'ACM (2 par défaut, comme dans le cours), puis *Calculer* : `dist()`, `hclust(..., "ward.D2")`, le dendrogramme et `plot_inertia_from_tree()`.
3. **Classes** : un curseur pour le nombre de classes. Le dendrogramme avec `rect.hclust()`, les classes sur le plan de l'ACM (`ggcloud_indiv()` + `ggadd_chulls()`) et les effectifs se mettent à jour aussitôt. Le bouton *Décrire les classes* produit le tableau croisé classes × variables (`tbl_svysummary()` sur des données pondérées, `tbl_summary()` sinon), avec une colonne Ensemble.
4. **Code** : l'ensemble de la démarche, dans l'ordre du cours.

# Tester le package

La version 0.6.0 a été testée dans un navigateur, application par application, jusqu'au bouton **Terminé**, sur PCF 2018 :

- `BaseR()` lancé dans une session vide : la base `Data/pcf18.rdata` est proposée, le tidyverse est coché ; à la fermeture, le tidyverse est chargé, `d`, `d2` et le design `dw` sont créés ;
- recherche et import des autres formats (`.RData` contenant deux bases, `.csv` à `;` et à `,`, `.xlsx`, `.sav`, `.rds`), dossiers cachés et `renv/` ignorés ;
- `RecodeR()`, `CondR()`, `TabR()`, `RegR()` (sur un design), `GeomR()` et `ClassR()` : packages cochés selon ce qui est déjà chargé, chargés à la fermeture, lignes `library()` en tête du code sans doublon ;
- un package déjà chargé est décoché ; un package absent affiche la commande `install.packages()`.

Les fonctions qui écrivent le code se testent aussi dans la console, sans interface : `BaseR_code()`, `recode_code()`, `regr_code()`, `geom_code()`, `condr_code()`, `tab_code()`, `classr_code()` et `code_import()` (voir les exemples en tête de chaque fichier du dossier `R/`).

Pistes d'amélioration :

- importer le **dictionnaire des codes** (fichier Excel) pour étiqueter automatiquement la base avec `labelled` ;
- une application pour l'**analyse de séquences**.
