# SCRIPT 7 - Agrégation des températures par strate géographique
# Objectif : calculer les températures moyennes journalières à 5 niveaux
#            géographiques emboîtés, pondérées par les surfaces des strates,
#            et préparer tous les fichiers nécessaires à l'application Shiny.
#
# Niveaux  : Station -> Canton -> Arrondissement -> Département -> Région -> France
#
# Input    : ../data/donnees_info_station_et_na.Rdata          (data_stations, script 5)
#            ../data/base de données temperature imputée.Rdata  (base_temperature, script 6)
#
# Output   : ../data/donnees_temperature_par_strate.Rdata      -> data_climat (liste 5 niveaux)
#            ../data/data_a_charger.Rdata                      -> objets cartographiques Shiny
#            ../data/donnees_carte_temperature_strate.Rdata    -> france_filter (cartes + croissance)
#
# Ces trois fichiers sont copiés automatiquement dans App shiny température/data/

library(tidyverse)
library(sf)
library(geodata)
library(data.table)
library(VIM)


# PARAMÈTRES ----

# Le dossier data/ est dans le répertoire parent du projet pipeline
DIR_GADM       <- file.path("..", "data", "gadm")
PATH_STATIONS  <- file.path("..", "data", "donnees_info_station_et_na.Rdata")
PATH_TEMP      <- file.path("..", "data", "base de données temperature imputée.Rdata")
PATH_CACHE_ARR <- file.path("..", "data", "données impute climat par arrondissement.Rdata")
PATH_STRATE    <- file.path("..", "data", "donnees_temperature_par_strate.Rdata")
PATH_SHINY     <- file.path("..", "data", "data_a_charger.Rdata")
PATH_CARTE     <- file.path("..", "data", "donnees_carte_temperature_strate.Rdata")

# Dossier data/ de l'application Shiny (pour la copie finale)
DIR_SHINY_APP  <- file.path("..", "App shiny température", "data")


# CHARGEMENT DES DONNÉES ----

load(PATH_STATIONS)  # -> data_stations
load(PATH_TEMP)      # -> base_temperature
gc()

data_climat <- base_temperature
rm(base_temperature)
gc()

# Ajout du statut actif/inactif et de l'indicateur de disponibilité température
setDT(data_stations)
data_stations[, `:=`(
  statut      = fifelse(derniere_activite == "2023-12-31", "Active", "Inactive"),
  temperature = fifelse(taux_na_TN * taux_na_TX < 1, "Oui", "Non")
)]


# DONNÉES GÉOGRAPHIQUES GADM ----
# Les objets GADM sont partagés entre les trois blocs du script.
# Le cache local (DIR_GADM) évite un re-téléchargement à chaque exécution.

dir.create(DIR_GADM, recursive = TRUE, showWarnings = FALSE)
message("Chargement des données géographiques GADM...")

## Niveau 4 : cantons ----

france_canton <- gadm("FRA", level = 4, path = DIR_GADM) |>
  st_as_sf() |>
  dplyr::select(NAME_1, NAME_2, NAME_3, NAME_4, geometry) |>
  rename(
    nom_region         = NAME_1,
    nom_departement    = NAME_2,
    nom_arrondissement = NAME_3,
    nom_canton         = NAME_4
  ) |>
  mutate(nom_departement = if_else(
    nom_departement %in% c("Corse-du-Sud", "Haute-Corse"), "Corse", nom_departement
  ))

coords_canton <- france_canton$geometry |> st_centroid() |> st_coordinates()
france_canton <- france_canton |>
  mutate(
    LON      = coords_canton[, 1],
    LAT      = coords_canton[, 2],
    surf_can = as.numeric(st_area(geometry) / 1e6)   # surface en km²
  )

## Niveau 3 : arrondissements ----

france_arr <- gadm("FRA", level = 3, path = DIR_GADM) |>
  st_as_sf() |>
  dplyr::select(NAME_1, NAME_2, NAME_3, geometry) |>
  rename(
    nom_region         = NAME_1,
    nom_departement    = NAME_2,
    nom_arrondissement = NAME_3
  ) |>
  mutate(
    nom_departement = if_else(
      nom_departement %in% c("Corse-du-Sud", "Haute-Corse"), "Corse", nom_departement
    ),
    surf_arr = as.numeric(st_area(geometry) / 1e6)
  )

coords_arr <- france_arr$geometry |> st_centroid() |> st_coordinates()
france_arr <- france_arr |>
  mutate(LON = coords_arr[, 1], LAT = coords_arr[, 2])

## Niveau 2 : départements ----

france_dep <- gadm("FRA", level = 2, path = DIR_GADM) |>
  st_as_sf() |>
  dplyr::select(NAME_1, NAME_2, CC_2, geometry) |>
  rename(nom_region = NAME_1, nom_departement = NAME_2, code = CC_2) |>
  mutate(
    code            = if_else(code %in% c("2A", "2B"), "20", code),
    nom_departement = if_else(
      nom_departement %in% c("Corse-du-Sud", "Haute-Corse"), "Corse", nom_departement
    ),
    departement     = as.numeric(code)
  ) |>
  group_by(departement, nom_departement, nom_region, code) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  mutate(surf_dep = as.numeric(st_area(geometry) / 1e6))

## Niveau 1 : régions  (bloc C uniquement) ----

france_reg <- gadm("FRA", level = 1, path = DIR_GADM) |>
  st_as_sf() |>
  dplyr::select(NAME_1, geometry) |>
  rename(nom_region = NAME_1)

## Niveau 0 : France entière  (bloc C uniquement) ----

france_nat <- gadm("FRA", level = 0, path = DIR_GADM) |>
  st_as_sf() |>
  dplyr::select(COUNTRY, geometry) |>
  rename(nom_france = COUNTRY) |>
  mutate(nom_france = "France")

message("Données géographiques chargées.")


# BLOC A — AGRÉGATION DES TEMPÉRATURES PAR STRATE ----
# Produit : PATH_STRATE -> data_climat (liste de 5 data.tables)

if (!file.exists(PATH_STRATE)) {
  
  message("--- Bloc A : agrégation des températures par strate ---")
  t0 <- Sys.time()
  
  data_climat_sta <- copy(data_climat)
  data_climat_sta[, ":="(TM = NULL, LON = NULL, LAT = NULL, ALTI = NULL)]
  data_climat_sta <- data_climat_sta |> 
    relocate(NUM_POSTE, date, TN, TX, tmoy)
  
  ## Jointures géographiques ----
  
  # Variables de regroupement : canton, arrondissement, département, région
  data_climat <- merge(
    data_climat,
    data_stations[, .(NUM_POSTE, nom_canton, nom_arrondissement, nom_departement, nom_region)],
    by = "NUM_POSTE"
  )
  
  # Surfaces nécessaires pour les pondérations
  france_canton_df <- as.data.table(france_canton)[,
                                                   .(nom_departement, nom_arrondissement, nom_canton, surf_can)]
  france_arr_df    <- as.data.table(france_arr)[,
                                                .(nom_departement, nom_arrondissement, surf_arr)]
  france_dep_df    <- as.data.table(france_dep)[,
                                                .(nom_departement, surf_dep)]
  
  data_climat <- merge(data_climat, france_canton_df,
                       by = c("nom_departement", "nom_arrondissement", "nom_canton"), all.x = TRUE)
  data_climat <- merge(data_climat, france_arr_df,
                       by = c("nom_departement", "nom_arrondissement"), all.x = TRUE)
  data_climat <- merge(data_climat, france_dep_df,
                       by = "nom_departement", all.x = TRUE)
  gc()
  
  ## Niveau canton ----
  # Moyenne simple des stations présentes dans le canton pour chaque jour
  
  data_climat_canton <- data_climat[, .(
    TN   = mean(TN,   na.rm = TRUE),
    TX   = mean(TX,   na.rm = TRUE),
    tmoy = mean(tmoy, na.rm = TRUE)
  ), by = .(nom_region, nom_departement, nom_arrondissement,
            nom_canton, surf_dep, surf_arr, surf_can, date)]
  gc()
  
  ## Niveau arrondissement ----
  # Moyenne des cantons pondérée par leur surface (km²)
  
  data_climat_arr <- data_climat_canton[, .(
    TN   = weighted.mean(TN,   surf_can, na.rm = TRUE),
    TX   = weighted.mean(TX,   surf_can, na.rm = TRUE),
    tmoy = weighted.mean(tmoy, surf_can, na.rm = TRUE)
  ), by = .(nom_region, nom_departement, nom_arrondissement, surf_arr, surf_dep, date)]
  
  # Expansion : produit cartésien arrondissements x dates pour créer des NA
  # explicites sur les arrondissements sans aucune station active
  france_arr_dt <- merge(
    as.data.table(france_arr)[, .(nom_region, nom_departement, nom_arrondissement, LON, LAT, surf_arr)],
    france_dep_df,
    by = "nom_departement", all.x = TRUE
  )
  
  dates_uniques   <- sort(unique(data_climat$date))
  n_arr           <- nrow(france_arr_dt)
  france_arr_full <- france_arr_dt[rep(seq_len(.N), each = length(dates_uniques))]
  france_arr_full[, date := rep(dates_uniques, times = n_arr)]
  
  data_climat_arr <- merge(
    france_arr_full,
    data_climat_arr[, c("surf_arr", "surf_dep") := NULL],
    by = c("date", "nom_region", "nom_departement", "nom_arrondissement"),
    all.x = TRUE, sort = FALSE
  )
  gc()
  
  ### Imputation kNN des arrondissements sans données ----
  
  if (!file.exists(PATH_CACHE_ARR)) {
    
    message("Imputation kNN des arrondissements manquants...")
    t1 <- Sys.time()
    
    arr_a_imputer <- data_climat_arr[, .(LON, LAT, TN, TX, date)]
    arr_a_imputer[,
                  c("TN2", "TX2") := VIM::kNN(
                    .SD,
                    variable   = c("TN", "TX"),
                    dist_var   = c("LON", "LAT"),
                    k          = 5,
                    weightDist = TRUE,
                    numFun     = weighted.mean,
                    imp_var    = FALSE
                  )[, c("TN", "TX")],
                  by      = .(date),
                  .SDcols = c("LON", "LAT", "TN", "TX")
    ]
    
    message("Imputation terminée en ",
            round(difftime(Sys.time(), t1, units = "mins"), 1), " min")
    save(arr_a_imputer, file = PATH_CACHE_ARR)
    
  } else {
    load(PATH_CACHE_ARR)
  }
  
  arr_a_imputer[, `:=`(TN = TN2, TX = TX2, TN2 = NULL, TX2 = NULL)]
  data_climat_arr[, c("LON", "LAT", "TN", "TX") := arr_a_imputer[, .(LON, LAT, TN, TX)]]
  data_climat_arr[, tmoy := (TX + TN) / 2]
  rm(arr_a_imputer)
  gc()
  
  ## Niveau département ----
  # Moyenne des arrondissements pondérée par leur surface
  
  data_climat_dep <- data_climat_arr[, .(
    TN   = weighted.mean(TN,   surf_arr, na.rm = TRUE),
    TX   = weighted.mean(TX,   surf_arr, na.rm = TRUE),
    tmoy = weighted.mean(tmoy, surf_arr, na.rm = TRUE)
  ), by = .(nom_region, nom_departement, surf_dep, date)]
  
  ## Niveau région ----
  
  data_climat_reg <- data_climat_arr[, .(
    TN   = weighted.mean(TN,   surf_arr, na.rm = TRUE),
    TX   = weighted.mean(TX,   surf_arr, na.rm = TRUE),
    tmoy = weighted.mean(tmoy, surf_arr, na.rm = TRUE)
  ), by = .(nom_region, date)]
  
  ## Niveau national ----
  
  data_climat_nat <- data_climat_arr[, .(
    TN   = weighted.mean(TN,   surf_arr, na.rm = TRUE),
    TX   = weighted.mean(TX,   surf_arr, na.rm = TRUE),
    tmoy = weighted.mean(tmoy, surf_arr, na.rm = TRUE)
  ), by = .(date)][, France := "France"]
  
  gc()
  
  ## Assemblage et sauvegarde ----
  
  data_climat_arr <- data_climat_arr[, .(nom_arrondissement, date, TN, TX, tmoy)]
  data_climat_dep <- data_climat_dep[, .(nom_departement,    date, TN, TX, tmoy)]
  
  rm(data_climat)
  
  data_climat <- list(
    "France"         = data_climat_nat,
    "Region"         = data_climat_reg,
    "Departement"    = data_climat_dep
#    "Arrondissement" = data_climat_arr,
#    "Station"        = data_climat_sta
  )
  
  rm(data_climat_nat, data_climat_reg, data_climat_dep,
     data_climat_arr, data_climat_sta)
  gc()
  
  save(data_climat, file = PATH_STRATE)
  message("Bloc A terminé en ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  
} else {
  message("Bloc A : cache trouvé, chargement...")
  load(PATH_STRATE)
}


# BLOC B — OBJETS CARTOGRAPHIQUES POUR LA SHINY ----
# Produit : PATH_SHINY -> data_stations, france_canton, france_arr, france_dep,
#                         data_periode_activ (Gantt des périodes d'activité)

if (!file.exists(PATH_SHINY)) {
  
  message("--- Bloc B : préparation des objets cartographiques Shiny ---")
  
  ## Enrichissement de france_dep ----
  # Ajout du nombre de stations (totales et actives) par département
  
  valeur_dep <- data_stations[, .(
    nbre_stat     = .N,
    nbre_stat_act = sum(statut == "Active")
  ), by = departement]
  
  france_dep <- merge(france_dep, valeur_dep, by = "departement")
  
  ## Gantt des périodes d'activité des stations ----
  # Chaque station est représentée par :
  #   - sa période d'activité globale  (Etat = "Donnée disponible")
  #   - ses périodes de NA superposées (Etat = "Donnée manquante" ou "Rupture")
  
  set.seed(0)
  data_gantt <- merge(
    data_stations[, .(NUM_POSTE, NOM_USUEL, departement, ALTI,
                      premiere_activite, derniere_activite)],
    as.data.table(france_dep)[, .(departement, nom = nom_departement)],
    by = "departement"
  )
  
  # Identifiant aléatoire par département pour l'ordre d'affichage
  data_gantt[, Id := sample(.N), by = departement]
  data_gantt[, `:=`(
    Etat              = "Donnée disponible",
    variable          = "rien",
    premiere_activite = as.Date(premiere_activite),
    derniere_activite = as.Date(derniere_activite)
  )]
  
  # Périodes de NA superposées
  data_na_gantt <- merge(
    base_periode_na,
    data_gantt[, .(NUM_POSTE, NOM_USUEL, departement, nom, ALTI, Id)],
    by = "NUM_POSTE"
  )
  data_na_gantt[, Etat := fifelse(variable != "Abscence", "Donnée manquante", "Rupture")]
  setnames(data_na_gantt, c("debut_na", "fin_na"), c("premiere_activite", "derniere_activite"))
  
  cols_gantt <- c("NUM_POSTE", "NOM_USUEL", "departement", "nom",
                  "ALTI", "premiere_activite", "derniere_activite", "variable", "Etat", "Id")
  
  data_periode_activ <- rbind(
    data_gantt[,    .SD, .SDcols = cols_gantt],
    data_na_gantt[, .SD, .SDcols = cols_gantt]
  )
  
  ## Sauvegarde ----
  
  save(data_stations, france_canton, france_arr, france_dep,
       data_periode_activ, file = PATH_SHINY)
  message("Bloc B terminé.")
  
} else {
  message("Bloc B : cache trouvé, chargement...")
  load(PATH_SHINY)
}


# BLOC C — CARTES DE TENDANCE THERMIQUE PAR STRATE ----
# Produit : PATH_CARTE -> france_filter (liste par strate)
#
# Le taux de croissance (°C/50 ans) est estimé par régression linéaire
# sur les températures moyennes journalières depuis 1980.

if (!file.exists(PATH_CARTE)) {
  
  message("--- Bloc C : calcul des taux de croissance thermique par strate ---")
  
  ## Fonction : taux de croissance thermique ----
  # Entrée  : data.table de températures + nom de la colonne de regroupement
  # Sortie  : pente de tmoy ~ date en °C/50 ans (régression linéaire depuis 1980)
  
  croissance_thermique <- function(dt_strate, by_var) {
    dt_strate[year(date) >= 1980, .(
      croiss = round(50 * 365.25 * coef(lm(tmoy ~ date))[2], 2)
    ), by = by_var]
  }
  
  ## Niveau national ----
  
  france_filter_nat <- france_nat |>
    left_join(
      croissance_thermique(data_climat$France, "France") |>
        rename(nom_france = France),
      by = "nom_france"
    ) |>
    mutate(code = "")
  
  ## Niveau région ----
  
  valeur_reg <- data_stations[, .(
    nbre_stat     = .N,
    nbre_stat_act = sum(statut == "Active")
  ), by = nom_region]
  
  france_filter_reg <- france_reg |>
    left_join(croissance_thermique(data_climat$Region, "nom_region"), by = "nom_region") |>
    left_join(valeur_reg, by = "nom_region") |>
    mutate(code = "")
  
  ## Niveau département ----
  
  valeur_dep2 <- data_stations[, .(
    nbre_stat     = .N,
    nbre_stat_act = sum(statut == "Active")
  ), by = departement]
  
  france_filter_dep <- france_dep |>
    left_join(
      croissance_thermique(data_climat$Departement, "nom_departement"),
      by = "nom_departement"
    )# |>
    #left_join(valeur_dep2, by = "departement")
  
  ## Niveau arrondissement ----
  
  valeur_arr <- data_stations[, .(
    nbre_stat     = .N,
    nbre_stat_act = sum(statut == "Active")
  ), by = nom_arrondissement]
  
  ## Assemblage et sauvegarde ----
  
  france_filter <- list(
    "National"       = france_filter_nat,
    "Region"         = france_filter_reg,
    "Departement"    = france_filter_dep
  )
  
  rm(france_filter_nat, france_filter_reg, france_filter_dep)
  gc()
  
  save(france_filter, file = PATH_CARTE)
  message("Bloc C terminé.")
  
} else {
  message("Bloc C : cache trouvé, chargement...")
  load(PATH_CARTE)
}


# EXPORT VERS L'APPLICATION SHINY ----
# Copie automatique des trois fichiers produits vers App shiny température/data/
# Cette étape s'exécute uniquement si le dossier Shiny est accessible.

if (dir.exists(DIR_SHINY_APP)) {
  
  message("Export vers l'application Shiny...")
  file.copy(PATH_STRATE, DIR_SHINY_APP, overwrite = TRUE)
  file.copy(PATH_SHINY,  DIR_SHINY_APP, overwrite = TRUE)
  file.copy(PATH_CARTE,  DIR_SHINY_APP, overwrite = TRUE)
  message("Export terminé : ", DIR_SHINY_APP)
  
} else {
  message("Dossier Shiny introuvable (", DIR_SHINY_APP, "). Export ignoré.")
}
