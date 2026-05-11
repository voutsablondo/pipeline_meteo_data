# SCRIPT 4 - Construction de la base des stations météo géoréférencées
# Objectif : associer à chaque station Météo France ses informations
#            géographiques et administratives (commune, département, région,
#            arrondissement, canton)
#
# Sources  : ../data/donnees temperatures par station.Rdata       (script 2)
#            IGN ADMIN-EXPRESS-COG-CARTO (shapefile WGS84, communes)
#            La Poste : base officielle des codes postaux
#            GADM     : cantons/arrondissements France (niveau 4)
#
# Output   : ../data/donnees base station.Rdata  (base_station)

library(sf)
library(tidyverse)
library(geodata)


# PARAMÈTRES ----
# Shapefile IGN ADMIN-EXPRESS-COG-CARTO (WGS84) - à télécharger depuis :
# https://data.geopf.fr/telechargement/download/ADMIN-EXPRESS-COG-CARTO/...

CHEMIN_SHAPEFILE <- file.path(
  "..", "data", "ADMIN-EXPRESS-COG-CARTO_3-2__SHP_WGS84G_FRA_2024-02-22",
  "ADMIN-EXPRESS-COG-CARTO", "1_DONNEES_LIVRAISON_2024-03-00171",
  "ADECOGC_3-2_SHP_WGS84G_FRA-ED2024-02-22", "COMMUNE.shp"
)

# URL La Poste - codes postaux officiels
URL_CODES_POSTAUX <- "https://datanova.laposte.fr/data-fair/api/v1/datasets/laposte-hexasmal/metadata-attachments/base-officielle-codes-postaux.csv"

DIR_GADM    <- file.path("..", "data", "gadm")
PATH_INPUT  <- file.path("..", "data", "donnees temperatures par station.Rdata")
PATH_CACHE  <- file.path("..", "data", "donnees pour creation base de station.Rdata")
PATH_OUTPUT <- file.path("..", "data", "donnees base station.Rdata")


# PARTIE A — AGRÉGATION DES STATIONS (une ligne par station) ----
# Input  : base temporelle (une ligne par station x date) issue du script 2
# Output : une ligne par station avec ses coordonnées et sa période d'activité

if (!file.exists(PATH_CACHE)) {
  
  message("Agrégation des stations...")
  load(PATH_INPUT)
  gc()
  
  t0 <- Sys.time()
  
  base <- base[, .(
    NOM_USUEL         = first(NOM_USUEL),
    LAT               = first(LAT),
    LON               = first(LON),
    ALTI              = first(ALTI),
    departement       = first(departement),
    premiere_activite = min(date),
    derniere_activite = max(date)
  ), by = NUM_POSTE]
  
  message("Agrégation terminée en ", round(difftime(Sys.time(), t0, units = "secs"), 0), " sec")
  
  save(base, file = PATH_CACHE)
  
} else {
  message("Cache agrégation trouvé, chargement...")
  load(PATH_CACHE)
}


# PARTIE B — CONSTRUCTION DU RÉFÉRENTIEL COMMUNAL ----
# Jointure entre :
#   - le shapefile IGN (polygones communes + codes INSEE/DEP/REG)
#   - la base La Poste (codes postaux + centroides)

stopifnot("Shapefile IGN introuvable." = file.exists(CHEMIN_SHAPEFILE))

## Chargement du shapefile IGN ----
# Polygones des communes de France métropolitaine

communes_ign <- st_read(CHEMIN_SHAPEFILE, quiet = TRUE) |>
  select(ID, NOM, INSEE_COM, INSEE_CAN, INSEE_ARR, INSEE_DEP, INSEE_REG, geometry) |>
  mutate(
    departement = if_else(INSEE_DEP %in% c("2A", "2B"), "20", INSEE_DEP) |> as.numeric()
  ) |>
  st_transform(crs = 4326)

# Correction d'un code INSEE erroné identifié manuellement
communes_ign <- communes_ign |>
  mutate(INSEE_COM = if_else(INSEE_COM == "14581", "14011", INSEE_COM))

## Chargement de la base codes postaux La Poste ----

codes_postaux <- read.csv(URL_CODES_POSTAUX) |>
  select(-ligne_5) |>
  rename(
    code_INSEE  = code_commune_insee,
    nom_commune = nom_de_la_commune,
    centroid    = X_geopoint
  ) |>
  distinct() |>
  mutate(
    departement = substr(code_INSEE, 1, if_else(nchar(code_INSEE) == 4, 1L, 2L)),
    departement = if_else(departement %in% c("2A", "2B"), "20", departement) |> as.numeric()
  ) |>
  filter(departement <= 95)

# Extraction des coordonnées depuis le champ centroid "lat,lon"
codes_postaux <- codes_postaux |>
  mutate(
    LAT = substr(centroid, 1, regexpr(",", centroid) - 1) |> as.numeric(),
    LON = substr(centroid, regexpr(",", centroid) + 1, nchar(centroid)) |> as.numeric()
  )

# Choix du code postal majoritaire quand plusieurs existent pour un même code INSEE
codes_postaux <- codes_postaux |>
  mutate(code_postal = VIM::maxCat(code_postal), .by = code_INSEE) |>
  distinct()


# PARTIE C — GESTION DES SOUS-ARRONDISSEMENTS SPÉCIAUX ----
# Paris (75), Marseille (13) et Lyon (69) ont des subdivisions absentes
# du shapefile IGN standard. On les géolocalise via GADM niveau 4.

subdivi_commune <- codes_postaux |>
  filter(!code_INSEE %in% communes_ign$INSEE_COM) |>
  filter(departement %in% c(13, 69, 75) & code_INSEE != 69114) |>
  distinct()

if (nrow(subdivi_commune) > 0) {
  
  message(nrow(subdivi_commune), " sous-arrondissements spéciaux à géolocaliser via GADM...")
  
  ## Chargement GADM niveau 4 (avec cache local) ----
  
  dir.create(DIR_GADM, recursive = TRUE, showWarnings = FALSE)
  data_canton <- gadm("FRA", level = 4, path = DIR_GADM) |>
    st_as_sf(crs = 4326) |>
    select(NAME_1, NAME_2, NAME_3, NAME_4) |>
    rename(
      nom_region         = NAME_1,
      nom_departement    = NAME_2,
      nom_arrondissement = NAME_3,
      nom_canton         = NAME_4
    ) |>
    mutate(nom_departement = if_else(
      nom_departement %in% c("Corse-du-Sud", "Haute-Corse"), "Corse", nom_departement
    ))
  
  ## Jointure spatiale : subdivisions → cantons GADM ----
  
  points_subdiv <- st_as_sf(
    subdivi_commune |> filter(!is.na(LON) & !is.na(LAT)),
    coords = c("LON", "LAT"), crs = 4326
  )
  
  indice_subdiv <- st_intersects(points_subdiv, data_canton)
  indice_subdiv[sapply(indice_subdiv, length) == 0] <- NA
  indice_subdiv <- sapply(indice_subdiv, first)
  
  # Pour les non-appariés : canton le plus proche
  pos_na_subdiv <- is.na(indice_subdiv)
  if (any(pos_na_subdiv)) {
    indice_subdiv[pos_na_subdiv] <- st_nearest_feature(
      points_subdiv[pos_na_subdiv, ], data_canton
    )
  }
  
  subdivi_commune <- bind_cols(
    subdivi_commune |> filter(!is.na(LON) & !is.na(LAT)),
    data_canton[indice_subdiv, ]
  ) |>
    mutate(INSEE_DEP = as.character(departement)) |>
    left_join(
      communes_ign |>
        st_drop_geometry() |>
        filter(NOM %in% c("Paris", "Marseille", "Lyon")) |>
        select(ID, INSEE_CAN, INSEE_ARR, INSEE_DEP, INSEE_REG),
      by = "INSEE_DEP"
    ) |>
    rename(INSEE_COM = code_INSEE, NOM = nom_canton) |>
    select(-nom_commune, -nom_arrondissement, -nom_departement, -nom_region)
  
} else {
  data_canton <- NULL
}


# PARTIE D — JOINTURE SPATIALE STATIONS → COMMUNES ----
# Chaque station est associée à sa commune via st_intersects.
# Les stations hors polygone (frontières) sont rattachées à la commune
# la plus proche dans leur département.

## Construction du référentiel communal complet ----
# Communes standards (IGN x La Poste) + subdivisions spéciales (Paris/Lyon/Marseille)

communes_standards <- communes_ign |>
  filter(INSEE_COM %in% codes_postaux$code_INSEE)

data_commune <- communes_standards |>
  merge(codes_postaux, by.x = c("departement", "INSEE_COM"), by.y = c("departement", "code_INSEE")) |>
  select(-nom_commune, libelle_d_acheminement) |>
  distinct()

if (!is.null(data_canton) && nrow(subdivi_commune) > 0) {
  data_commune <- data_commune |>
    bind_rows(subdivi_commune)
}

## Jointure spatiale : station → commune ----

points_stations <- st_as_sf(
  base |> select(LON, LAT, departement),
  coords = c("LON", "LAT"), crs = 4326
)

indice <- st_intersects(points_stations, data_commune)
names(indice) <- base$NUM_POSTE
indice[sapply(indice, length) == 0] <- NA
indice <- sapply(indice, first)

# Stations hors polygone → commune la plus proche dans le même département
pos_na <- is.na(indice)
if (any(pos_na)) {
  message(sum(pos_na), " stations hors polygone, rattachement par proximité...")
  result <- sapply(which(pos_na), function(i) {
    communes_dep <- data_commune[data_commune$departement == points_stations$departement[i], ]
    idx_local    <- st_nearest_feature(points_stations[i, ], communes_dep)
    which(row.names(data_commune) == row.names(communes_dep)[idx_local])
  })
}

indice[pos_na] <- result
indice[sapply(indice, length) == 0] <- NA
indice <- unlist(indice)

# Intégration des données communales dans la base stations
base <- cbind(
  base |> rename(departement_base = departement),
  data_commune[indice, ] |> select(-LON, -LAT) |> st_drop_geometry()
) |>
  filter(departement_base == departement) |>
  select(-departement_base)
rownames(base) <- NULL


# PARTIE E — JOINTURE SPATIALE STATIONS → CANTONS/ARRONDISSEMENTS ----
# Enrichissement via GADM niveau 4 : noms de région, département,
# arrondissement et canton (nécessaires pour l'agrégation dans l'app Shiny)

## Chargement GADM niveau 4 (réutilisation du cache si chargé en partie C) ----

if (is.null(data_canton)) {
  dir.create(DIR_GADM, recursive = TRUE, showWarnings = FALSE)
  data_canton <- gadm("FRA", level = 4, path = DIR_GADM) |>
    st_as_sf(crs = 4326) |>
    select(GID_4, NAME_1, NAME_2, NAME_3, NAME_4) |>
    rename(
      id_canton          = GID_4,
      nom_region         = NAME_1,
      nom_departement    = NAME_2,
      nom_arrondissement = NAME_3,
      nom_canton         = NAME_4
    ) |>
    mutate(nom_departement = if_else(
      nom_departement %in% c("Corse-du-Sud", "Haute-Corse"), "Corse", nom_departement
    ))
}

## Jointure spatiale : station → canton ----

points_stations <- st_as_sf(
  base |> select(LON, LAT, departement),
  coords = c("LON", "LAT"), crs = 4326
)

indice_canton <- st_intersects(points_stations, data_canton)
names(indice_canton) <- base$NUM_POSTE
indice_canton[sapply(indice_canton, length) == 0] <- NA
indice_canton <- sapply(indice_canton, first)

# Stations hors canton → canton le plus proche
pos_na <- is.na(indice_canton)
if (any(pos_na)) {
  indice_canton[pos_na] <- st_nearest_feature(points_stations[pos_na, ], data_canton)
}

# Intégration dans la base et suppression des incohérences de frontière
base <- cbind(base, data_canton[indice_canton, ] |> st_drop_geometry())
rownames(base) <- NULL

base <- base |>
  filter(departement == VIM::maxCat(departement), .by = nom_departement)


# SAUVEGARDE ----

base_station <- base |> rename(nom_commune = NOM)

save(base_station, file = PATH_OUTPUT)
message("Base stations sauvegardée : ", PATH_OUTPUT)