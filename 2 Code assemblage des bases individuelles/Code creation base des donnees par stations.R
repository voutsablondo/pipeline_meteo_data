# SCRIPT 2 - Assemblage des bases individuelles par département
# Input  : Fichiers bruts téléchargés dans ../data/Bases archives/  (script 1)
# Output : ../data/donnees temperatures par station.Rdata
#          (base filtrée : France métropolitaine, 1950-2023, stations actives)

library(tidyverse)
library(data.table)
library(R.utils)    # nécessaire pour la lecture des fichiers .gz par fread()


# PARAMÈTRES ----

DIR_ARCHIVES <- file.path("..", "data", "Bases archives")   # fichiers bruts du script 1
DIR_DATA     <- file.path("..", "data")                     # dossier de sortie
DATE_LIMITE  <- as.Date("2024-01-01")                       # date de fin d'extraction
ANNEE_SEUIL  <- 1950                                        # on retire les fichiers antérieurs

# Colonnes à conserver dans la base finale
COLS_FINALES <- c("NUM_POSTE", "NOM_USUEL", "departement",
                  "LAT", "LON", "ALTI", "date", "TX", "TN", "TM")


# FONCTION : détection des NA en début et fin de série temporelle ----
# Retourne TRUE pour les observations situées avant la première valeur non-NA
# ou après la dernière — ces périodes "extrémales" sont ensuite supprimées.

detect_na_pattern <- function(x) {
  first_non_na <- which(!is.na(x))[1]
  last_non_na  <- tail(which(!is.na(x)), 1)
  
  if (is.na(first_non_na)) {
    return(rep(TRUE, length(x)))   # série entièrement NA : tout à supprimer
  }
  
  seq_along(x) < first_non_na | seq_along(x) > last_non_na
}


# CONSTRUCTION DE LA BASE BRUTE ASSEMBLÉE ----

path_assemblee <- file.path(DIR_DATA, "base_assemblee_avec_donnees_stations.Rdata")

if (!file.exists(path_assemblee)) {
  
  message("Construction de la base assemblée...")
  t0 <- Sys.time()
  
  ## Listage et filtrage des fichiers disponibles ----
  
  fichier_vent <- list.files(DIR_ARCHIVES)
  
  # Extraction du numéro de département depuis le nom de fichier
  # Format attendu : "...departement_XX_..." ou "...departement_XXX_..."
  dep <- gsub("[^0-9]", "", substr(fichier_vent, start = 18, stop = 20)) |>
    as.numeric()
  names(dep) <- fichier_vent
  
  # Suppression des DOM-TOM (départements >= 96)
  fichier_vent <- fichier_vent[dep < 96]
  dep          <- dep[dep < 96]
  
  # Suppression des fichiers antérieurs à l'année seuil
  fichier_vent <- fichier_vent[!grepl(as.character(ANNEE_SEUIL - 1), fichier_vent)]
  dep          <- dep[names(dep) %in% fichier_vent]
  
  departements <- unique(dep)
  
  ## Importation et assemblage département par département ----
  
  base_list <- vector("list", length(departements))
  
  for (i in seq_along(departements)) {
    
    dep_actuel   <- departements[i]
    fichiers_dep <- names(dep[dep == dep_actuel])
    
    # Lecture et empilement de toutes les périodes du département
    don_list <- lapply(fichiers_dep, function(nom) {
      fread(file.path(DIR_ARCHIVES, nom))
    })
    don <- rbindlist(don_list, fill = TRUE)
    
    # Création des colonnes temporelles et du numéro de département
    don[, `:=`(
      departement = dep_actuel,
      annee       = substr(AAAAMMJJ, 1, 4),
      mois        = substr(AAAAMMJJ, 5, 6),
      jour        = substr(AAAAMMJJ, 7, 8)
    )]
    don[, date := as.Date(paste(annee, mois, jour, sep = "-"))]
    
    # Sélection des colonnes utiles (RR non conservée)
    don <- don[, .SD, .SDcols = intersect(COLS_FINALES, names(don))]
    
    base_list[[i]] <- don
  }
  
  base <- rbindlist(base_list, fill = TRUE)
  gc()
  
  message("Assemblage terminé en ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  save(base, file = path_assemblee)
  
} else {
  message("Base assemblée trouvée, chargement en cours...")
  load(path_assemblee)
}


# NETTOYAGE DE LA BASE ----

gc()

## 1. Suppression des stations sans aucune donnée de température ----

stations_sans_temp <- base[,
                           .(all_na = all(is.na(TX) & is.na(TN))), by = NUM_POSTE
][all_na == TRUE, NUM_POSTE]

base <- base[!NUM_POSTE %in% stations_sans_temp]

## 2. Suppression des dates au-delà de la période d'intérêt ----

base <- base[date < DATE_LIMITE]

## 3. Tri chronologique par station ----

setorder(base, NUM_POSTE, date)
gc()

## 4. Suppression des périodes extrémales de NA ----
# Les NA initiaux et finaux par station ne sont pas interpolables

base[, prod     := fifelse(is.na(TX) & is.na(TN), NA_real_, 1)]
base[, supprime := detect_na_pattern(prod), by = NUM_POSTE]
base <- base[supprime == FALSE]
base[, c("prod", "supprime") := NULL]


# SAUVEGARDE ----

path_output <- file.path(DIR_DATA, "donnees temperatures par station.Rdata")
save(base, file = path_output)
message("Base finale sauvegardée : ", path_output)