# SCRIPT 1 - Importation des données Météo France
# Source originale : https://r.iresmi.net/posts/2023/meteofrance/
# Données          : Observations quotidiennes RR-T-Vent par département
# API              : data.gouv.fr (dataset 6569b51ae64326786e4e8e1a)
# Output           : Fichiers bruts téléchargés dans ../data/Bases archives/

library(tidyverse)
library(httr)
library(glue)
library(janitor)
library(jsonlite)


# PARAMÈTRES ----

# Identifiant du dataset Météo France sur data.gouv.fr
DATASET_ID <- "6569b51ae64326786e4e8e1a"

# Dossier de destination dans le répertoire parent du projet pipeline
DIR_OUTPUT <- file.path("..", "data", "Bases archives")


# CRÉATION DU DOSSIER DE DESTINATION ----

if (!dir.exists(DIR_OUTPUT)) {
  dir.create(DIR_OUTPUT, recursive = TRUE)
  message("Dossier créé : ", DIR_OUTPUT)
}


# RÉCUPÉRATION DE LA LISTE DES FICHIERS VIA L'API ----

base_url <- glue("https://www.data.gouv.fr/api/2/datasets/{DATASET_ID}/")

## Étape 1 : compter le nombre total de fichiers ----

response_count <- GET(base_url)
stop_for_status(response_count, "accéder à l'API data.gouv.fr")

n_files <- content(response_count) |>
  pluck("resources", "total")

message(glue("{n_files} fichiers trouvés sur data.gouv.fr"))

## Étape 2 : récupérer les métadonnées de tous les fichiers ----

response_files <- GET(
  glue("{base_url}resources/?page=1&page_size={n_files}&type=main")
)
stop_for_status(response_files, "récupérer la liste des fichiers")

files_available <- response_files |>
  content(as = "text", encoding = "UTF-8") |>
  fromJSON(flatten = TRUE) |>
  pluck("data") |>
  as_tibble(.name_repair = make_clean_names)


# TÉLÉCHARGEMENT DES FICHIERS RR-T-Vent ----
# Filtrage : uniquement les fichiers d'observations quotidiennes RR-T-Vent
# Téléchargement ignoré si le dossier est déjà non vide (évite les re-téléchargements)

files_to_download <- files_available |>
  filter(str_detect(title, "RR-T-Vent"))

message(glue("{nrow(files_to_download)} fichiers RR-T-Vent à télécharger"))

if (length(list.files(DIR_OUTPUT)) == 0) {
  
  files_to_download |>
    pwalk(\(url, title, format, ...) {
      
      dest <- file.path(DIR_OUTPUT, glue("{title}.{format}"))
      
      tryCatch({
        GET(url, write_disk(dest, overwrite = TRUE))
        message("Téléchargé : ", title)
      }, error = function(e) {
        warning("Échec du téléchargement : ", title, " - ", e$message)
      })
      
    }, .progress = TRUE)
  
  message("Téléchargement terminé.")
  
} else {
  message("Dossier non vide : téléchargement ignoré. Supprime le contenu pour forcer.")
}