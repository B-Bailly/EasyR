# EasyR : des interfaces clic-bouton pour l'analyse d'enquêtes avec R

EasyR rassemble sept petites applications sur le modèle de `questionr::irec()`. Chacune ouvre une fenêtre à onglets et **écrit le code R** correspondant à vos choix, puis l'insère dans votre script. Toutes sont aussi accessibles depuis le menu **Addins** de RStudio.

| Fonction | Rôle |
|---|---|
| `BaseR()` | Construire une base de travail : sélectionner, décrire, mettre au bon format, renommer ; obtenir une base ou un design pondéré |
| `RecodeR()` | Recoder des variables à la chaîne |
| `CondR()` | Recodages avancés : conditions, calculs, grappes de variables |
| `TabR()` | Tableaux gtsummary avec aperçu en temps réel et exports |
| `RegR()` | Régression linéaire ou logistique (choisie automatiquement) |
| `GeomR()` | ACM, ACM spécifique, AFC ou ACP |
| `ClassR()` | Classification ascendante hiérarchique |

Toutes acceptent une base de données ou un design pondéré (`survey` ou `srvyr`).

Chaque application s'ouvre sur la page **« 0. Packages »** : « Voulez-vous charger les packages nécessaires à la fonction ? ». Les packages qui ne sont pas encore chargés sont cochés automatiquement ; ils sont chargés en cliquant sur **Terminé**, et les lignes `library()` sont ajoutées en tête du code.

Lancé sans base, `BaseR()` cherche les fichiers de données du projet (`.rdata`, `.rds`, `.csv`, `.xlsx`, `.sav`, `.dta`...) dans son dossier et ses sous-dossiers, et propose directement de les importer.

## Installation

```r
# 1. Les packages utilisés par les applications et par le code qu'elles produisent
source("https://raw.githubusercontent.com/B-Bailly/EasyR/main/outils/packages_EasyR.R")

# 2. EasyR
remotes::install_github("B-Bailly/EasyR")
```

Pour mettre à jour EasyR, relancez simplement `remotes::install_github("B-Bailly/EasyR")`.

## Utilisation

Ouvrez votre projet RStudio, puis :

```r
library(EasyR)
BaseR()     # propose d'importer les données du projet et de charger le tidyverse
```

Ou, sur une base déjà chargée :

```r
BaseR(d)    # construire une base de travail (ou un design pondéré)
RecodeR(d)  # recoder des variables à la chaîne
CondR(d)    # recodages avancés
TabR(d)     # tableaux gtsummary
RegR(d)     # régressions
GeomR(d)    # analyses factorielles
ClassR(d)   # classification ascendante hiérarchique
```

Le bouton **Terminé** ferme la fenêtre et insère le code dans le script. Ce code doit y rester : c'est lui qui permet de refaire l'analyse.

## Documentation

- Le wiki du projet : <https://github.com/B-Bailly/EasyR/wiki>
- Le tutoriel, avec des captures d'écran de chaque application : <https://b-bailly.github.io/cours-quanti/easyr/>
- La documentation détaillée des applications et de leur construction : [LISEZMOI.md](LISEZMOI.md)
- La fiche pour les étudiant·es : [outils/EasyR_fiche_etudiants.docx](outils/EasyR_fiche_etudiants.docx)
- Les changements d'une version à l'autre : [NEWS.md](NEWS.md)

## Licence

GPL-3. Auteur : Baptiste Bailly.
