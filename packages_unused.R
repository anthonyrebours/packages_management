


# Packages utilisés dans projets ------------------------------------------
## Fonction pour extraire les packages via library() ou require()
extract_used_packages <- function(file_path) {
  lines <- readLines(file_path)
  # Chercher les appels à library() ou require()
  used_packages <- unique(grep("library\\(|require\\(", lines, value = TRUE))
  # Extraire le nom du package
  package_names <- gsub("library\\(|\\)|require\\(|\"|'", "", used_packages)
  package_names <- gsub("#.*$", "", package_names)
  package_names <- trimws(package_names)
  package_names <- package_names[package_names != ""]
  return(package_names)
}

## Fonction pour extraire les packages chargés via p_load()
extract_p_load_packages <- function(file_path) {
  lines <- readLines(file_path)
  p_load_start <- grep("p_load\\(", lines)
  if (length(p_load_start) == 0) {
    return(character(0))
  }
  p_load_end <- grep("\\).*$", lines)
  p_load_end <- p_load_end[p_load_end > p_load_start][1]
  p_load_content <- paste(lines[p_load_start:p_load_end], collapse = "\n")
  packages <- gsub(".*p_load\\(", "", p_load_content)
  packages <- gsub("\\).*", "", packages)
  # packages <- gsub("#.*$", "", packages)
  packages <- unlist(strsplit(packages, split = ","))
  packages <- trimws(gsub("\"|\'", "", packages))
  packages <- packages[packages != ""]
  return(unique(packages))
}

## Lister tous les fichiers R et Rmd dans un dossier et ses sous-dossiers
list_files <- list.files(pattern = "R$|Rmd$|qmd$", recursive = TRUE)

## Extraire les packages utilisés dans tous les fichiers
all_used_packages <- unlist(lapply(list_files, extract_used_packages))
all_p_load_packages <- unlist(lapply(list_files, extract_p_load_packages))
all_used_packages <- unique(c(all_used_packages, all_p_load_packages))

## Afficher les packages utilisés
print(all_used_packages)


# Lister dépendances des packages utilisés --------------------------------
## Fonction pour lister toutes les dépendances d'un package
get_dependencies <- function(package_name) {
  deps <- tools::package_dependencies(package_name, recursive = TRUE)
  return(deps[[package_name]])
}

## Lister toutes les dépendances pour tous les packages utilisés
all_dependencies <- unlist(lapply(all_used_packages, get_dependencies))
all_dependencies <- unique(all_dependencies)

## Afficher les dépendances
print(all_dependencies)


# Comparaison avec packages installées ------------------------------------
## Lister tous les packages installés
installed_packages <- rownames(installed.packages())

## Identifier les packages inutilisés
unused_packages <- setdiff(installed_packages, c(all_used_packages, all_dependencies))

## Afficher les packages inutilisés
print(unused_packages)

