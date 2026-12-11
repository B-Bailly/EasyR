# ---------------------------------------------------------------------------
# utils_import.R : trouver et importer les bases de données du projet (BaseR)
#
# BaseR() cherche les fichiers de données dans le dossier du projet RStudio
# (le répertoire de travail) et ses sous-dossiers, et propose directement de
# les importer. Le code d'import est ajouté en tête du code généré.
# ---------------------------------------------------------------------------

#' Extensions de fichiers de données reconnues
#' @noRd
EXTENSIONS_DONNEES <- c("rdata", "rda", "rds", "csv", "xlsx", "xls", "sav", "dta", "sas7bdat")

#' Trouver les fichiers de données du projet
#'
#' Parcourt le dossier et ses sous-dossiers (3 niveaux au plus), sans entrer
#' dans les dossiers cachés ou techniques. Si le répertoire de travail est le
#' dossier personnel (aucun projet ouvert), seul le premier niveau est parcouru.
#'
#' @param racine dossier de départ (par défaut, le répertoire de travail)
#' @param profondeur nombre de niveaux de sous-dossiers parcourus
#' @param max_dossiers nombre maximal de dossiers parcourus
#' @return les chemins des fichiers, relatifs à la racine, les dossiers de
#'   données (Data, Données...) en premier
#' @export
#' @examples
#' \dontrun{
#' fichiers_donnees()
#' }
fichiers_donnees <- function(racine = ".", profondeur = 3, max_dossiers = 300) {
  if (normalizePath(racine, mustWork = FALSE) == normalizePath("~", mustWork = FALSE)) profondeur <- 0
  exclus <- c("renv", "packrat", "node_modules", "library", "appdata", "_book", "_freeze",
              "site_libs", "rsconnect")
  motif <- paste0("\\.(", paste(EXTENSIONS_DONNEES, collapse = "|"), ")$")
  trouves <- character(0)
  a_voir <- ""
  niveau <- 0
  vus <- 0
  while (length(a_voir) > 0 && niveau <= profondeur && vus < max_dossiers) {
    suivants <- character(0)
    for (d in a_voir) {
      vus <- vus + 1
      if (vus > max_dossiers) break
      chemin <- if (d == "") racine else file.path(racine, d)
      f <- list.files(chemin, pattern = motif, ignore.case = TRUE)
      f <- f[!dir.exists(file.path(chemin, f))]
      trouves <- c(trouves, if (d == "") f else file.path(d, f))
      sous <- list.dirs(chemin, full.names = FALSE, recursive = FALSE)
      sous <- sous[!startsWith(sous, ".") & !tolower(sous) %in% exclus]
      suivants <- c(suivants, if (d == "") sous else file.path(d, sous))
    }
    a_voir <- suivants
    niveau <- niveau + 1
  }
  if (length(trouves) == 0) return(character(0))
  # d'abord les dossiers de données, puis les fichiers les moins profonds
  dossier <- tolower(sub("/.*", "", trouves))
  prioritaire <- dossier %in% c("data", "donnees", "données", "bases", "base") & grepl("/", trouves)
  profondeur_f <- lengths(regmatches(trouves, gregexpr("/", trouves)))
  trouves[order(!prioritaire, profondeur_f, tolower(trouves))]
}

#' Extension d'un fichier, en minuscules
#' @noRd
extension <- function(chemin) tolower(sub(".*\\.", "", basename(chemin)))

#' Séparateur probable d'un fichier csv : ";" (Excel français) ou ","
#' @noRd
separateur_csv <- function(chemin) {
  l <- tryCatch(readLines(chemin, n = 5, warn = FALSE), error = function(e) "")
  pv <- sum(lengths(regmatches(l, gregexpr(";", l, fixed = TRUE))))
  v <- sum(lengths(regmatches(l, gregexpr(",", l, fixed = TRUE))))
  if (pv > v) ";" else ","
}

#' Générer le code d'import d'un fichier de données
#'
#' @param chemin chemin du fichier, relatif au dossier du projet
#' @param nom nom à donner à la base dans R
#' @param objet pour un fichier .rdata : le nom de la base qu'il contient
#' @return le code, sous forme de texte
#' @export
#' @examples
#' cat(code_import("Data/pcf18.rdata", nom = "d", objet = "tt"))
#' cat(code_import("Data/enquete.xlsx", nom = "d"))
code_import <- function(chemin, nom = "d", objet = NULL) {
  ch <- encodeString(gsub("\\\\", "/", chemin), quote = "\"")
  n <- bt(nom)
  switch(extension(chemin),
    rdata = ,
    rda = if (is.null(objet) || identical(objet, nom)) {
      sprintf("load(%s)", ch)
    } else {
      sprintf("load(%s)\n%s <- %s", ch, n, bt(objet))
    },
    rds = sprintf("%s <- readRDS(%s)", n, ch),
    csv = if (separateur_csv(chemin) == ";") {
      sprintf("%s <- read_csv2(%s)", n, ch)
    } else {
      sprintf("%s <- read_csv(%s)", n, ch)
    },
    xlsx = ,
    xls = sprintf("%s <- readxl::read_excel(%s)", n, ch),
    sav = sprintf("%s <- haven::read_sav(%s)", n, ch),
    dta = sprintf("%s <- haven::read_dta(%s)", n, ch),
    sas7bdat = sprintf("%s <- haven::read_sas(%s)", n, ch),
    stop("Format de fichier non reconnu : ", chemin)
  )
}

#' Package nécessaire pour lire un fichier (en plus de R de base)
#' @noRd
package_lecture <- function(chemin) {
  switch(extension(chemin),
    csv = "readr", xlsx = , xls = "readxl", sav = , dta = , sas7bdat = "haven",
    NULL
  )
}

#' Les bases de données (data frames) contenues dans un fichier .rdata
#' @noRd
bases_rdata <- function(chemin) {
  e <- new.env()
  load(chemin, envir = e)
  objs <- ls(e)
  objs[vapply(objs, function(o) is.data.frame(get(o, envir = e)), logical(1))]
}

#' Lire un fichier en exécutant le code d'import (dans un environnement à part)
#'
#' On exécute le code même qui sera inséré dans le script : ce que l'on voit
#' dans l'application est exactement ce que donnera le code.
#' @noRd
lire_fichier <- function(chemin, nom = "d", objet = NULL) {
  pk <- package_lecture(chemin)
  if (!is.null(pk) && !requireNamespace(pk, quietly = TRUE)) {
    stop(sprintf("Pour lire ce fichier, installez d'abord le package %s : install.packages(\"%s\")", pk, pk))
  }
  # read_csv() et read_csv2() viennent de readr (chargé avec le tidyverse)
  parent <- if (identical(pk, "readr")) asNamespace("readr") else .GlobalEnv
  e <- new.env(parent = parent)
  suppressMessages(eval(parse(text = code_import(chemin, nom = nom, objet = objet)), envir = e))
  get(nom, envir = e)
}
